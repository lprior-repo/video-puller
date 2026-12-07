/// HTTP Request Handlers
///
/// Contains all the request handlers for the web application.
/// Handlers interact with the database through the context.
import core/subscription_manager
import domain/core_types.{Completed, Downloading, Failed, Pending}
import domain/media_server
import domain/subscription_types.{
  type SeenVideo, type SubscriptionStatus, SeenVideo,
}
import domain/types
import engine/channel_import.{ImportSummary}
import engine/nfo
import engine/playback_history
import engine/recovery_store
import engine/shell
import engine/subscription_progress
import engine/subscription_settings
import engine/youtube_session
import engine/ytdl_sub
import engine/ytdlp
import envoy
import gleam/bit_array
import gleam/bytes_tree
import gleam/erlang/process
import gleam/int
import gleam/io
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import gleam/uri
import infra/db
import infra/jellyfin
import infra/platform
import infra/repo
import infra/subscription_repo
import lustre/attribute.{class}
import lustre/element.{type Element, text, to_document_string}
import lustre/element/html.{a, div, h2, li, p, ul}
import simplifile
import web/jellyfin_setup
import web/library_feed
import web/middleware.{type Context, html_response, json_response, redirect}
import web/templates
import wisp.{type Request, type Response}

/// Check the database and scheduler mailbox, so an external watchdog also
/// detects a live VM whose subscription actor has stopped responding.
pub fn health(_req: Request, ctx: Context) -> Response {
  // Check database connectivity by running a simple query
  case check_database_connection(ctx.db) {
    Ok(_) -> {
      let scheduler_ok = scheduler_responsive(ctx)
      let body =
        json.object([
          #(
            "status",
            json.string(case scheduler_ok {
              True -> "ok"
              False -> "error"
            }),
          ),
          #("database", json.string("connected")),
          #("downloads", recovery_store.to_json(recovery_store.load())),
          #("youtube_session", json.string(youtube_session.status())),
          #(
            "auto_download_enabled",
            json.bool(case subscription_repo.get_config(ctx.db) {
              Ok(config) -> config.enabled
              Error(_) -> False
            }),
          ),
          #(
            "scheduler",
            json.string(case ctx.subscription_manager, scheduler_ok {
              None, _ -> "not_configured"
              Some(_), True -> "responsive"
              Some(_), False -> "unresponsive"
            }),
          ),
        ])
        |> json.to_string

      json_response(
        case scheduler_ok {
          True -> 200
          False -> 503
        },
        body,
      )
    }
    Error(_) -> {
      let body =
        json.object([
          #("status", json.string("error")),
          #("database", json.string("disconnected")),
        ])
        |> json.to_string

      json_response(503, body)
    }
  }
}

fn scheduler_responsive(ctx: Context) -> Bool {
  case ctx.subscription_manager {
    None -> True
    Some(manager) ->
      case process.subject_owner(manager) {
        Error(_) -> False
        Ok(_) -> {
          let reply = process.new_subject()
          process.send(manager, subscription_manager.GetStatus(reply))
          case process.receive(reply, 500) {
            Ok(_) -> True
            Error(_) -> False
          }
        }
      }
  }
}

/// Check database connectivity by executing a simple query
fn check_database_connection(conn: db.Db) -> Result(Nil, db.DbError) {
  // Try to execute a simple query to verify database connectivity
  db.exec_raw(conn, "SELECT 1")
}

/// Dashboard handler - shows list of all jobs
pub fn dashboard(_req: Request, ctx: Context) -> Response {
  render_download_form(ctx, 200, templates.DownloadDraft("", "", True), None)
}

fn render_download_form(
  ctx: Context,
  status: Int,
  draft: templates.DownloadDraft,
  notice: Option(templates.FormNotice),
) -> Response {
  case repo.list_jobs(ctx.db, None) {
    Ok(jobs) -> {
      templates.layout(
        "Download",
        templates.dashboard_page_with_feedback(
          jobs,
          current_download_config(ctx).output_directory,
          draft,
          notice,
        ),
      )
      |> html_response(status, _)
    }
    Error(err) -> {
      io.println("Failed to fetch jobs: " <> string.inspect(err))
      templates.layout(
        "Error",
        templates.error_page(500, "Failed to load jobs"),
      )
      |> html_response(500, _)
    }
  }
}

fn download_draft(values: List(#(String, String))) -> templates.DownloadDraft {
  templates.DownloadDraft(
    list.key_find(values, "url") |> result.unwrap(""),
    list.key_find(values, "urls") |> result.unwrap(""),
    get_form_bool(values, "start_downloads"),
  )
}

fn download_error(
  ctx: Context,
  status: Int,
  draft: templates.DownloadDraft,
  message: String,
) -> Response {
  render_download_form(
    ctx,
    status,
    draft,
    Some(templates.FormNotice(True, message)),
  )
}

/// Create a new job from form submission
pub fn create_job(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  let draft = download_draft(form_data.values)
  case list.key_find(form_data.values, "url") {
    Ok(url_value) ->
      case validate_video_url(url_value) {
        Ok(validated_url) -> {
          case youtube_subscription_request(ctx, validated_url) {
            Some(channel) ->
              case media_server.from_env() {
                Ok(media_server.Jellyfin) ->
                  save_added_channels(
                    ctx,
                    [channel],
                    draft.start_youtube,
                    False,
                    Some(jellyfin_setup.Draft(
                      draft.url,
                      "",
                      draft.start_youtube,
                    )),
                  )
                _ -> stage_video_requests(ctx, [channel])
              }
            None -> {
              let job_id = generate_job_id()
              let timestamp = get_timestamp()

              case repo.insert_job(ctx.db, job_id, validated_url, timestamp) {
                Ok(_) -> {
                  io.println("Created job: " <> types.job_id_to_string(job_id))
                  redirect(to: "/queue")
                }
                Error(err) -> {
                  io.println("Failed to create job: " <> string.inspect(err))
                  download_error(
                    ctx,
                    500,
                    draft,
                    "The download could not be queued. Your link is still below; try again.",
                  )
                }
              }
            }
          }
        }
        Error(reason) ->
          download_error(ctx, 400, draft, "Invalid URL: " <> reason)
      }
    Error(_) ->
      download_error(
        ctx,
        400,
        draft,
        "Missing URL: URL is required. Paste a complete video link below.",
      )
  }
}

/// Get a specific job by ID
pub fn get_job(_req: Request, _ctx: Context, _id: String) -> Response {
  // For now, just redirect to dashboard since we don't have a detail view
  redirect(to: "/")
}

/// Validate every line before any channel or job is written.
pub fn create_batch_jobs(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  let draft = download_draft(form_data.values)
  case validate_batch_urls(draft.urls) {
    Error(message) -> download_error(ctx, 400, draft, message)
    Ok(urls) -> {
      let youtube =
        list.filter_map(urls, fn(url) {
          youtube_subscription_request(ctx, url) |> option.to_result(Nil)
        })
      let other =
        list.filter(urls, fn(url) {
          youtube_subscription_request(ctx, url) == None
        })
      let saved = case youtube, media_server.from_env() {
        [], _ -> Ok(Nil)
        _, Ok(media_server.Jellyfin) ->
          persist_added_channels(ctx, youtube, draft.start_youtube)
          |> result.replace(Nil)
          |> result.map_error(fn(error) {
            case error {
              ChannelsNotSaved(message) ->
                "Your YouTube links could not be saved. " <> message
              ChannelsSavedButPaused(message) ->
                "Your YouTube links were saved, but downloads could not start. "
                <> message
                <> " No other-site downloads were queued. Use Your library to start the saved links."
            }
          })
        _, _ -> persist_video_requests(ctx, youtube)
      }
      case saved {
        Error(message) -> download_error(ctx, 503, draft, message)
        Ok(_) ->
          case repo.insert_jobs_batch(ctx.db, other, get_timestamp()) {
            Ok(_) ->
              redirect(to: case other, youtube, media_server.from_env() {
                [], _, Ok(media_server.Jellyfin) ->
                  "/subscriptions?notice="
                  <> case draft.start_youtube {
                    True -> "links-started"
                    False -> "links-added"
                  }
                [], _, _ -> "/subscriptions"
                _, [], _ -> "/queue"
                _, _, _ ->
                  "/queue?youtube="
                  <> case draft.start_youtube {
                    True -> "started"
                    False -> "saved"
                  }
              })
            Error(error) -> {
              io.println("Batch insert failed: " <> string.inspect(error))
              download_error(
                ctx,
                500,
                draft,
                "The queue could not save every link. Check Queue before retrying; some links may already be queued. "
                  <> case youtube {
                  [] -> "Your pasted links are still below."
                  _ -> "Your YouTube links are saved in Your library."
                },
              )
            }
          }
      }
    }
  }
}

fn validate_batch_urls(content: String) -> Result(List(String), String) {
  case string.byte_size(content) > channel_import.subscription_file_max_bytes {
    True -> Error("Use a batch smaller than 256 KiB. No links were added.")
    False -> {
      use urls <- result.try(
        content
        |> string.split("\n")
        |> list.index_map(fn(line, index) { #(string.trim(line), index + 1) })
        |> list.try_fold([], fn(urls, row) {
          let #(line, number) = row
          case line {
            "" -> Ok(urls)
            _ ->
              validate_video_url(line)
              |> result.map(fn(url) { [url, ..urls] })
              |> result.map_error(fn(message) {
                "Line "
                <> int.to_string(number)
                <> ": "
                <> message
                <> ". No links were added. Correct this line and submit the batch again."
              })
          }
        }),
      )
      case urls {
        [] ->
          Error(
            "Paste at least one complete video URL, one per line. No links were added.",
          )
        _ -> Ok(list.reverse(urls))
      }
    }
  }
}

/// One coordinator owns YouTube work, so manual requests cannot race the
/// subscription pool or bypass its metadata, Plex and idempotency policy.
fn youtube_subscription_request(
  ctx: Context,
  url: String,
) -> Option(ytdl_sub.Channel) {
  case ctx.subscription_manager, media_server.from_env() {
    None, Ok(media_server.Plex) -> None
    _, _ ->
      case channel_import.parse_subscription_file(url) {
        Ok([channel]) -> Some(channel)
        _ -> None
      }
  }
}

fn persist_video_requests(
  ctx: Context,
  channels: List(ytdl_sub.Channel),
) -> Result(Nil, String) {
  case channels {
    [] -> Ok(Nil)
    _ -> {
      use summary <- result.try(channel_import.add_desired_channels(
        channels,
        ytdl_sub.layout_from_env().channels_file,
      ))
      case summary.added > 0 {
        True -> reload_subscription_channels(ctx)
        False -> Nil
      }
      Ok(Nil)
    }
  }
}

fn stage_video_requests(
  ctx: Context,
  channels: List(ytdl_sub.Channel),
) -> Response {
  case persist_video_requests(ctx, channels) {
    Ok(_) -> redirect("/subscriptions")
    Error(error) -> channel_import_error(error)
  }
}

/// Queue page handler - keep queued and active work visible until it finishes.
pub fn queue(req: Request, ctx: Context) -> Response {
  case repo.list_jobs(ctx.db, None) {
    Ok(all_jobs) -> {
      let jobs =
        list.filter(all_jobs, fn(job) {
          case job.status {
            Pending | Downloading(_) -> True
            _ -> False
          }
        })
      let youtube_notice = case
        wisp.get_query(req) |> list.key_find("youtube")
      {
        Ok("started") ->
          "Your YouTube links are saved in Your library; automatic downloads are enabled. Other-site downloads appear below."
        Ok("saved") ->
          "Your YouTube links are saved in Your library. Their download schedule was left unchanged. Other-site downloads appear below."
        _ -> ""
      }
      templates.layout(
        "Queue",
        div([], [
          case youtube_notice {
            "" -> text("")
            _ ->
              p([class("form-notice"), attribute.attribute("role", "status")], [
                text(youtube_notice),
              ])
          },
          templates.queue_page(jobs),
        ]),
      )
      |> html_response(200, _)
    }
    Error(err) -> {
      io.println("Failed to fetch pending jobs: " <> string.inspect(err))
      templates.layout(
        "Error",
        templates.error_page(500, "Failed to load queue"),
      )
      |> html_response(500, _)
    }
  }
}

/// History page handler - shows completed and failed jobs
pub fn history(req: Request, ctx: Context) -> Response {
  let filter = case wisp.get_query(req) |> list.key_find("filter") {
    Ok("completed") -> "completed"
    Ok("failed") -> "failed"
    _ -> "all"
  }

  // Fetch all jobs and filter to completed/failed
  case repo.list_jobs(ctx.db, option.None) {
    Ok(all_jobs) -> {
      // Filter to only show completed or failed jobs
      let history_jobs =
        list.filter(all_jobs, fn(job) {
          case job.status, filter {
            Completed, "all" | Completed, "completed" -> True
            Failed(_), "all" | Failed(_), "failed" -> True
            _, _ -> False
          }
        })

      templates.layout(
        "History",
        templates.history_page(
          history_jobs,
          filter,
          current_download_config(ctx).output_directory,
        ),
      )
      |> html_response(200, _)
    }
    Error(err) -> {
      io.println("Failed to fetch history: " <> string.inspect(err))
      templates.layout(
        "Error",
        templates.error_page(500, "Failed to load history"),
      )
      |> html_response(500, _)
    }
  }
}

/// About page handler
pub fn about(_req: Request, _ctx: Context) -> Response {
  templates.layout("About", about_content())
  |> html_response(200, _)
}

/// Settings page handler - load config from database.
pub fn settings(req: Request, ctx: Context) -> Response {
  let notice = case wisp.get_query(req) |> list.key_find("saved") {
    Ok("true") ->
      Some(templates.FormNotice(
        False,
        "Download settings saved. New other-site downloads use these settings; active downloads keep their existing settings.",
      ))
    _ -> None
  }
  render_download_settings(ctx, 200, None, notice)
}

fn current_download_config(ctx: Context) -> ytdlp.DownloadConfig {
  repo.get_download_config(ctx.db)
  |> result.unwrap(ytdlp.default_config())
  |> effective_download_config(ctx.output_directory)
}

fn render_download_settings(
  ctx: Context,
  status: Int,
  draft: Option(List(#(String, String))),
  notice: Option(templates.FormNotice),
) -> Response {
  templates.layout(
    "Settings",
    templates.settings_page_with_feedback(
      current_download_config(ctx),
      get_ytdlp_version(),
      draft,
      notice,
    ),
  )
  |> html_response(status, _)
}

fn effective_download_config(
  config: ytdlp.DownloadConfig,
  configured_output_directory: String,
) -> ytdlp.DownloadConfig {
  case config.output_directory == "./downloads" {
    True ->
      ytdlp.DownloadConfig(
        ..config,
        output_directory: configured_output_directory,
      )
    False ->
      ytdlp.resolve_output_directory(config, ytdl_sub.layout_from_env().root)
  }
}

/// Save only fully validated settings; an invalid form keeps every draft value.
pub fn update_settings(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  case parse_download_settings(form_data.values, ctx) {
    Error(message) ->
      render_download_settings(
        ctx,
        400,
        Some(form_data.values),
        Some(templates.FormNotice(
          True,
          message <> " Your settings have not changed.",
        )),
      )
    Ok(config) ->
      case repo.update_download_config(ctx.db, config, get_timestamp()) {
        Ok(_) -> redirect("/settings?saved=true")
        Error(error) -> {
          io.println(
            "Failed to save download settings: " <> string.inspect(error),
          )
          render_download_settings(
            ctx,
            500,
            Some(form_data.values),
            Some(templates.FormNotice(
              True,
              "The settings could not be saved. Your draft is still below; try again.",
            )),
          )
        }
      }
  }
}

fn parse_download_settings(
  values: List(#(String, String)),
  ctx: Context,
) -> Result(ytdlp.DownloadConfig, String) {
  let current = current_download_config(ctx)
  use output_directory <- result.try(validate_setting_text(
    get_form_string(values, "output_directory", current.output_directory),
    "Download directory",
    4096,
  ))
  use format <- result.try(validate_setting_text(
    get_form_string(values, "format", current.format),
    "Video format",
    2048,
  ))
  use max_filesize <- result.try(validate_byte_quantity(
    get_form_string(values, "max_filesize", current.max_filesize),
    "Maximum file size",
    False,
  ))
  use bandwidth_limit <- result.try(validate_byte_quantity(
    get_form_string(values, "bandwidth_limit", current.bandwidth_limit),
    "Bandwidth limit",
    True,
  ))
  use timeout <- result.try(form_bounded_int(
    values,
    "download_timeout_minutes",
    "Download timeout",
    current.download_timeout_ms / 60_000,
    1,
    240,
  ))
  use delay <- result.try(form_bounded_int(
    values,
    "rate_limit_delay_ms",
    "Rate limit delay",
    current.rate_limit_delay_ms,
    0,
    10_000,
  ))
  let audio_choice =
    get_form_string(
      values,
      "audio_format",
      ytdlp.audio_format_to_string(current.audio_format),
    )
  use audio_format <- result.try(case string.lowercase(audio_choice) {
    "best" | "mp3" | "aac" | "opus" ->
      Ok(ytdlp.string_to_audio_format(audio_choice))
    _ -> Error("Choose Best Available, MP3, AAC, or Opus for the audio format.")
  })
  Ok(
    ytdlp.DownloadConfig(
      output_directory: output_directory,
      format: format,
      max_filesize: max_filesize,
      audio_only: get_form_bool(values, "audio_only"),
      audio_format: audio_format,
      allow_playlist: get_form_bool(values, "allow_playlist"),
      download_timeout_ms: timeout * 60_000,
      rate_limit_delay_ms: delay,
      bandwidth_limit: bandwidth_limit,
      use_channel_folders: get_form_bool(values, "use_channel_folders"),
    )
    |> ytdlp.resolve_output_directory(ytdl_sub.layout_from_env().root),
  )
}

fn validate_setting_text(
  value: String,
  label: String,
  maximum: Int,
) -> Result(String, String) {
  case
    value != ""
    && string.length(value) <= maximum
    && !list.any(["\n", "\r", "\u{0}"], fn(character) {
      string.contains(value, character)
    })
  {
    True -> Ok(value)
    False ->
      Error(
        label
        <> " is required and must be one line of at most "
        <> int.to_string(maximum)
        <> " characters.",
      )
  }
}

fn form_bounded_int(
  values: List(#(String, String)),
  key: String,
  label: String,
  default: Int,
  minimum: Int,
  maximum: Int,
) -> Result(Int, String) {
  case get_form_string(values, key, int.to_string(default)) |> int.parse {
    Ok(value) if value >= minimum && value <= maximum -> Ok(value)
    _ ->
      Error(
        label
        <> " must be a whole number from "
        <> int.to_string(minimum)
        <> " to "
        <> int.to_string(maximum)
        <> ".",
      )
  }
}

/// yt-dlp's common positive decimal sizes: bytes, K, M, G, T or P.
fn validate_byte_quantity(
  value: String,
  label: String,
  allow_empty: Bool,
) -> Result(String, String) {
  let lower = string.lowercase(value)
  let number = case
    list.any(["k", "m", "g", "t", "p"], fn(unit) {
      string.ends_with(lower, unit)
    })
  {
    True -> string.drop_end(lower, 1)
    False -> lower
  }
  let valid_number = case string.split(number, ".") {
    [integer] -> decimal_digits(integer)
    [integer, fraction] -> decimal_digits(integer) && decimal_digits(fraction)
    _ -> False
  }
  let positive =
    string.to_graphemes(number)
    |> list.any(fn(character) { string.contains("123456789", character) })
  case
    value == ""
    && allow_empty
    || string.length(value) <= 32
    && valid_number
    && positive
  {
    True -> Ok(value)
    False ->
      Error(
        label
        <> " must be a positive size such as 750M, 2G, or 1.5M."
        <> case allow_empty {
          True -> " Leave it empty for unlimited bandwidth."
          False -> ""
        },
      )
  }
}

fn decimal_digits(value: String) -> Bool {
  value != ""
  && list.all(string.to_graphemes(value), fn(character) {
    string.contains("0123456789", character)
  })
}

/// Open downloads folder handler - opens the downloads directory in file manager
pub fn open_folder(_req: Request, ctx: Context) -> Response {
  let directory = current_download_config(ctx).output_directory
  case simplifile.is_directory(directory) {
    Ok(True) ->
      case open_directory(directory) {
        Ok(_) -> redirect(to: "/download")
        Error(_) ->
          download_error(
            ctx,
            500,
            templates.DownloadDraft("", "", True),
            "The folder could not be opened on this computer. Open it in your file manager: "
              <> directory,
          )
      }
    _ ->
      download_error(
        ctx,
        400,
        templates.DownloadDraft("", "", True),
        "The download directory does not exist or cannot be read: "
          <> directory
          <> ". Check Download settings, or create the directory before opening it.",
      )
  }
}

/// Open a directory in the file manager based on platform
fn open_directory(directory: String) -> Result(Nil, Nil) {
  case platform.is_windows() {
    True ->
      platform.windows_command(["open-directory", directory])
      |> result.replace(Nil)
      |> result.map_error(fn(_) { Nil })
    False -> open_unix_directory(directory)
  }
}

fn open_unix_directory(directory: String) -> Result(Nil, Nil) {
  // Detect platform using uname
  let platform_result =
    run_command("uname", ["-s"])
    |> result.map(string.lowercase)

  case platform_result {
    Ok(platform) -> {
      case string.contains(platform, "darwin") {
        True -> {
          // macOS: use 'open' to open directory in Finder
          run_command("open", [directory]) |> result.replace(Nil)
        }
        False -> {
          // Linux: use xdg-open to open directory
          run_command("xdg-open", [directory]) |> result.replace(Nil)
        }
      }
    }
    Error(_) -> {
      // Fallback to Linux behavior if platform detection fails
      run_command("xdg-open", [directory]) |> result.replace(Nil)
    }
  }
}

/// Show file in folder handler - opens file manager with file selected
pub fn show_in_folder(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  case list.key_find(form_data.values, "path") {
    Error(_) ->
      history_action_error(
        ctx,
        400,
        "No file was selected. Return to the download below and choose Show in Folder again.",
      )
    Ok(path) ->
      case simplifile.is_file(path) {
        Ok(True) ->
          case open_file_manager(path) {
            Ok(_) -> redirect(to: "/history")
            Error(_) ->
              history_action_error(
                ctx,
                500,
                "The containing folder could not be opened on this computer. Open your file manager and go to "
                  <> platform.dirname(path)
                  <> ". The download record is kept below.",
              )
          }
        _ ->
          history_action_error(
            ctx,
            404,
            "This downloaded file no longer exists or cannot be accessed: "
              <> path
              <> ". Check whether it was moved or the drive is connected. Its history is kept below.",
          )
      }
  }
}

fn history_action_error(
  ctx: Context,
  status: Int,
  message: String,
) -> Response {
  let jobs =
    repo.list_jobs(ctx.db, None)
    |> result.unwrap([])
    |> list.filter(fn(job) {
      case job.status {
        Completed | Failed(_) -> True
        _ -> False
      }
    })
  templates.layout(
    "History",
    div([], [
      p(
        [class("form-feedback is-error"), attribute.attribute("role", "alert")],
        [text(message)],
      ),
      p([], [
        a([attribute.href("/history")], [text("Return to download history")]),
      ]),
      templates.history_page(
        jobs,
        "all",
        current_download_config(ctx).output_directory,
      ),
    ]),
  )
  |> html_response(status, _)
}

/// Open file manager with the file selected based on platform
fn open_file_manager(file_path: String) -> Result(Nil, Nil) {
  case platform.is_windows() {
    True -> open_directory(platform.dirname(file_path))
    False -> open_unix_file_manager(file_path)
  }
}

fn open_unix_file_manager(file_path: String) -> Result(Nil, Nil) {
  // Detect platform using uname
  let platform_result =
    run_command("uname", ["-s"])
    |> result.map(string.lowercase)

  case platform_result {
    Ok(platform) -> {
      case string.contains(platform, "darwin") {
        True -> {
          // macOS: use 'open -R' to reveal file in Finder
          run_command("open", ["-R", file_path]) |> result.replace(Nil)
        }
        False -> {
          // Linux: use xdg-open on parent directory
          // Extract parent directory from file path
          let parent_dir = get_parent_directory(file_path)
          run_command("xdg-open", [parent_dir]) |> result.replace(Nil)
        }
      }
    }
    Error(_) -> {
      // Fallback to Linux behavior if platform detection fails
      let parent_dir = get_parent_directory(file_path)
      run_command("xdg-open", [parent_dir]) |> result.replace(Nil)
    }
  }
}

/// Run a shell command safely using the shell module
fn run_command(cmd: String, args: List(String)) -> Result(String, Nil) {
  case shell.run_with_timeout(cmd, args, 5000) {
    Ok(shell.ShellResult(exit_code: 0, stdout: output, ..)) -> Ok(output)
    _ -> Error(Nil)
  }
}

/// Get parent directory from a file path
pub fn get_parent_directory(path: String) -> String {
  platform.dirname(path)
}

/// About page content
fn about_content() -> Element(a) {
  div([class("bg-gray-800 rounded-lg shadow-lg px-6 py-8")], [
    h2([class("text-2xl font-bold mb-4")], [text("About FractalVideoEater")]),
    p([class("text-gray-300 mb-4")], [
      text(
        "FractalVideoEater is a video download management system built with Gleam. It uses yt-dlp under the hood to support downloading from hundreds of video platforms.",
      ),
    ]),
    h2([class("text-xl font-semibold mb-2 mt-6")], [text("Features")]),
    ul([class("list-disc list-inside text-gray-300 mb-4")], [
      li([], [text("Queue-based download management")]),
      li([], [text("Support for 1000+ video sites via yt-dlp")]),
      li([], [text("Progress tracking and status updates")]),
      li([], [text("Automatic retry on failure")]),
      li([], [text("Built with OTP for fault tolerance")]),
    ]),
    h2([class("text-xl font-semibold mb-2 mt-6")], [text("Technology")]),
    p([class("text-gray-300")], [
      text("Built with "),
      a(
        [
          attribute.href("https://gleam.run"),
          attribute.attribute("target", "_blank"),
        ],
        [text("Gleam")],
      ),
      text(", "),
      a(
        [
          attribute.href("https://github.com/gleam-wisp/wisp"),
          attribute.attribute("target", "_blank"),
        ],
        [text("Wisp")],
      ),
      text(", and "),
      a(
        [
          attribute.href("https://github.com/lustre-labs/lustre"),
          attribute.attribute("target", "_blank"),
        ],
        [text("Lustre")],
      ),
      text("."),
    ]),
  ])
}

/// Validate a video URL
pub fn validate_video_url(url: String) -> Result(String, String) {
  let trimmed = string.trim(url)
  case trimmed {
    "" -> Error("URL cannot be empty")
    _ ->
      case
        string.starts_with(trimmed, "http://")
        || string.starts_with(trimmed, "https://")
      {
        False -> Error("URL must start with http:// or https://")
        True ->
          case
            string.length(trimmed) <= 2048
            && !list.any([" ", "\t", "\r", "\n", "\u{0}"], fn(character) {
              string.contains(trimmed, character)
            })
          {
            False ->
              Error(
                "Use one complete URL of at most 2048 characters, without spaces or line breaks",
              )
            True ->
              case uri.parse(trimmed) {
                Ok(uri.Uri(host: Some(host), ..)) if host != "" -> {
                  case
                    list.contains(
                      [
                        "youtube.com",
                        "www.youtube.com",
                        "m.youtube.com",
                        "music.youtube.com",
                        "youtu.be",
                      ],
                      string.lowercase(host),
                    )
                  {
                    False -> Ok(trimmed)
                    True ->
                      case channel_import.parse_subscription_file(trimmed) {
                        Ok([_]) -> Ok(trimmed)
                        _ ->
                          Error(
                            "Use a complete YouTube channel, playlist, or video URL",
                          )
                      }
                  }
                }
                _ ->
                  Error(
                    "URL must include a valid website address after http:// or https://",
                  )
              }
          }
      }
  }
}

/// Generate a unique job ID
fn generate_job_id() -> types.JobId {
  let id = generate_uuid()
  types.new_job_id(id)
}

/// Generate a UUID using Erlang's crypto module
fn generate_uuid() -> String {
  let bytes = crypto_strong_rand_bytes(16)
  bytes_to_hex(bytes)
}

@external(erlang, "crypto", "strong_rand_bytes")
fn crypto_strong_rand_bytes(n: Int) -> BitArray

/// Convert bytes to hex string
fn bytes_to_hex(bytes: BitArray) -> String {
  bytes
  |> binary_to_hex_list
  |> list.map(int_to_hex_char)
  |> string.concat
}

@external(erlang, "binary", "bin_to_list")
fn binary_to_hex_list(bytes: BitArray) -> List(Int)

fn int_to_hex_char(n: Int) -> String {
  let high = n / 16
  let low = n % 16
  hex_digit(high) <> hex_digit(low)
}

fn hex_digit(n: Int) -> String {
  case n {
    0 -> "0"
    1 -> "1"
    2 -> "2"
    3 -> "3"
    4 -> "4"
    5 -> "5"
    6 -> "6"
    7 -> "7"
    8 -> "8"
    9 -> "9"
    10 -> "a"
    11 -> "b"
    12 -> "c"
    13 -> "d"
    14 -> "e"
    _ -> "f"
  }
}

/// Get current Unix timestamp
type TimeUnit {
  Second
}

@external(erlang, "erlang", "system_time")
fn get_system_time_seconds(unit: TimeUnit) -> Int

fn get_timestamp() -> Int {
  get_system_time_seconds(Second)
}

// =============================================================================
// Subscription Handlers
// =============================================================================

/// Subscriptions page handler - shows subscription settings and recent videos
pub fn subscriptions(req: Request, ctx: Context) -> Response {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      render_jellyfin_setup(ctx, 200, setup_notice(req), None)
    _ -> legacy_subscriptions(ctx)
  }
}

fn legacy_subscriptions(ctx: Context) -> Response {
  let layout = ytdl_sub.layout_from_env()
  // Load subscription config
  let config = case subscription_repo.get_config(ctx.db) {
    Ok(c) -> c
    Error(_) -> subscription_types.default_config()
  }

  // Get subscription status if manager is available
  let status = get_subscription_status(ctx)

  templates.layout(
    "Subscriptions",
    templates.subscriptions_page(
      config,
      status,
      layout.library_dir,
      subscription_settings.load(),
      get_ytdlp_version(),
      plex_library_url(),
      subscription_progress.read_snapshots(layout.root),
      subscription_repo.count_downloaded(ctx.db)
        |> result.unwrap(0),
      case envoy.get("PLEX_PLAYBACK_ACCOUNT_ID") {
        Ok(value) if value != "" ->
          playback_history.count_since(
            layout.root,
            get_timestamp() - 90 * 86_400,
          )
          |> option.from_result
        _ -> None
      },
    ),
  )
  |> html_response(200, _)
}

fn render_jellyfin_setup(
  ctx: Context,
  status_code: Int,
  notice: Option(jellyfin_setup.Notice),
  draft: Option(jellyfin_setup.Draft),
) -> Response {
  render_jellyfin_setup_with_upload(ctx, status_code, notice, draft, None)
}

fn render_jellyfin_setup_with_upload(
  ctx: Context,
  status_code: Int,
  notice: Option(jellyfin_setup.Notice),
  draft: Option(jellyfin_setup.Draft),
  upload_error: Option(jellyfin_setup.UploadError),
) -> Response {
  let layout = ytdl_sub.layout_from_env()
  let config =
    subscription_repo.get_config(ctx.db)
    |> result.unwrap(subscription_types.default_config())
  let draft =
    option.unwrap(draft, jellyfin_setup.Draft("", "", !config.enabled))
  let state =
    jellyfin_setup.State(
      channels: channel_import.read_desired_channels(layout.channels_file),
      notice: notice,
      draft: draft,
      scheduler_available: case ctx.subscription_manager {
        Some(manager) -> process.subject_owner(manager) |> result.is_ok
        None -> False
      },
      upload_error: upload_error,
    )
  templates.layout(
    "Your library",
    jellyfin_setup.page(
      config,
      get_subscription_status(ctx),
      layout.library_dir,
      subscription_settings.load(),
      get_ytdlp_version(),
      plex_library_url(),
      subscription_progress.read_snapshots(layout.root),
      subscription_repo.count_downloaded(ctx.db) |> result.unwrap(0),
      state,
    ),
  )
  |> html_response(status_code, _)
}

fn setup_notice(req: Request) -> Option(jellyfin_setup.Notice) {
  let notice =
    wisp.get_query(req)
    |> list.key_find("notice")
    |> result.unwrap("")
  case notice {
    "links-started" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "YouTube links saved · downloads enabled",
        "Your pasted links are now in your saved subscriptions. Video Puller has been asked to check all saved channels; progress appears below.",
      ))
    "links-added" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "YouTube links saved",
        "Your pasted links are now in your saved subscriptions. The automatic download schedule was left unchanged. Use Start automatic downloads below when you are ready.",
      ))
    "channel-added" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Channel saved",
        "It is now in your saved subscriptions. You can add another channel below.",
      ))
    "channel-started" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Channel saved · downloads enabled",
        "Video Puller has been asked to check your channels. Progress appears below when the check starts.",
      ))
    "already-following" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Attention,
        "You already follow this channel",
        "Your saved list is unchanged. Add a different channel, or check your downloads below.",
      ))
    "file-imported" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Subscriptions imported",
        "New entries were added to your saved list. Existing subscriptions were kept and duplicate URLs were skipped.",
      ))
    "file-started" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Subscriptions imported · downloads enabled",
        "Your existing subscriptions were kept. Video Puller has been asked to check your channels.",
      ))
    "nothing-new" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Attention,
        "These subscriptions are already saved",
        "The file was valid and contained no new channels. Your existing list is unchanged.",
      ))
    "downloads-started" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Automatic downloads enabled",
        "A channel check has been requested. Completed videos will appear below.",
      ))
    "downloads-paused" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Automatic downloads paused",
        "Future scheduled checks are paused. A check already in progress will finish; your saved channels and videos are kept.",
      ))
    "check-requested" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Channel check requested",
        "Progress will appear below. If a check is already running, it continues without starting another one.",
      ))
    "settings-saved" ->
      Some(jellyfin_setup.Notice(
        jellyfin_setup.Success,
        "Settings saved",
        "Your saved schedule and download preferences are now in use.",
      ))
    _ -> None
  }
}

fn setup_error(
  ctx: Context,
  status_code: Int,
  title: String,
  message: String,
  draft: Option(jellyfin_setup.Draft),
) -> Response {
  render_jellyfin_setup(
    ctx,
    status_code,
    Some(jellyfin_setup.Notice(jellyfin_setup.Failure, title, message)),
    draft,
  )
}

/// Small live status fragment; it deliberately performs no library or metadata
/// traversal and does not replace the independently loaded video grid.
pub fn subscriptions_live(_req: Request, ctx: Context) -> Response {
  let layout = ytdl_sub.layout_from_env()
  let status = get_subscription_status(ctx)
  let progress = subscription_progress.read_snapshots(layout.root)
  let count = subscription_repo.count_downloaded(ctx.db) |> result.unwrap(0)
  case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      jellyfin_setup.live_fragment(
        status,
        progress,
        count,
        channel_import.read_desired_channels(layout.channels_file)
          |> result.map(fn(channels) { channels != [] })
          |> result.unwrap(False),
      )
    _ -> templates.subscription_live_fragment(status, progress, count)
  }
  |> to_document_string
  |> html_response(200, _)
}

/// Rich video grid endpoint loaded outside the page's navigation response and
/// refreshed only when the completed-video count changes.
pub fn subscriptions_feed(_req: Request, ctx: Context) -> Response {
  let layout = ytdl_sub.layout_from_env()
  let videos = case subscription_repo.list_downloaded_videos(ctx.db, 200) {
    Ok(videos) -> list.map(videos, enrich_seen_video)
    Error(_) -> []
  }
  let library_count =
    subscription_repo.count_downloaded(ctx.db)
    |> result.unwrap(list.length(videos))
  templates.subscription_feed_fragment(
    library_feed.cards(layout, videos),
    library_count,
  )
  |> to_document_string
  |> html_response(200, _)
}

/// Import channels pasted from YouTube or supplied in channels.txt format.
pub fn import_subscription_channels(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  let pasted =
    form_data.values
    |> list.find(fn(pair) { pair.0 == "channel_text" })
    |> result.map(fn(pair) { pair.1 })
  case pasted {
    Error(_) ->
      templates.layout(
        "Channel import",
        templates.error_page(400, "Paste a channel list to import."),
      )
      |> html_response(400, _)
    Ok(content) -> {
      let channels_file = ytdl_sub.layout_from_env().channels_file
      case channel_import.reconcile_content(content, channels_file) {
        Ok(ImportSummary(added, removed, found)) -> {
          reload_subscription_channels(ctx)
          templates.layout(
            "Channels imported",
            templates.channel_import_result(added, list.length(removed), found),
          )
          |> html_response(200, _)
        }
        Error(err) ->
          templates.layout("Channel import", templates.error_page(400, err))
          |> html_response(400, _)
      }
    }
  }
}

/// Add one URL to the pending desired channel list without replacing it.
pub fn add_subscription_channel(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> add_jellyfin_channel(form_data.values, ctx)
    _ -> add_legacy_subscription_channel(form_data.values, ctx)
  }
}

fn add_legacy_subscription_channel(
  values: List(#(String, String)),
  ctx: Context,
) -> Response {
  let url = form_value(values, "channel_url")
  let supplied_label = form_value(values, "channel_label")
  case url {
    Error(_) ->
      channel_import_error("Enter a YouTube channel, playlist, or video URL.")
    Ok(raw_url) ->
      case channel_import.parse_channels(raw_url) {
        [parsed] -> {
          let label = case supplied_label {
            Ok(value) -> {
              let value = string.trim(value)
              case string.is_empty(value) {
                True -> parsed.label
                False -> Some(value)
              }
            }
            _ -> parsed.label
          }
          let channel = ytdl_sub.Channel(label, parsed.url)
          let channels_file = ytdl_sub.layout_from_env().channels_file
          case channel_import.add_desired_channel(channel, channels_file) {
            Ok(ImportSummary(added, removed, found)) -> {
              reload_subscription_channels(ctx)
              templates.layout(
                "Channel added",
                templates.channel_import_result(
                  added,
                  list.length(removed),
                  found,
                ),
              )
              |> html_response(200, _)
            }
            Error(err) -> channel_import_error(err)
          }
        }
        _ ->
          channel_import_error(
            "Enter one valid YouTube channel, playlist, or video URL.",
          )
      }
  }
}

fn add_jellyfin_channel(
  values: List(#(String, String)),
  ctx: Context,
) -> Response {
  let draft =
    jellyfin_setup.Draft(
      form_value(values, "channel_url") |> result.unwrap(""),
      form_value(values, "channel_label") |> result.unwrap(""),
      get_form_bool(values, "start_downloads"),
    )
  case channel_from_form(draft.url, draft.label) {
    Error(message) ->
      setup_error(ctx, 400, "Check the channel details", message, Some(draft))
    Ok(channel) ->
      save_added_channels(
        ctx,
        [channel],
        draft.start_downloads,
        False,
        Some(draft),
      )
  }
}

/// A single-channel form cannot inject extra rows into the existing text format.
pub fn channel_from_form(
  raw_url: String,
  raw_label: String,
) -> Result(ytdl_sub.Channel, String) {
  let url = string.trim(raw_url)
  let label = string.trim(raw_label)
  case
    url == ""
    || string.length(url) > 2048
    || string.contains(url, "\n")
    || string.contains(url, "\r")
  {
    True -> Error("Enter one complete YouTube channel, playlist, or video URL.")
    False ->
      case
        string.length(label) > 120
        || list.any(["\n", "\r", "="], fn(character) {
          string.contains(label, character)
        })
      {
        True ->
          Error(
            "Use a display name of up to 120 characters, without line breaks or =.",
          )
        False ->
          case channel_import.parse_subscription_file(url) {
            Ok([parsed]) ->
              Ok(ytdl_sub.Channel(
                case label {
                  "" -> parsed.label
                  _ -> Some(label)
                },
                parsed.url,
              ))
            _ ->
              Error(
                "Use a public YouTube link such as https://www.youtube.com/@channel.",
              )
          }
      }
  }
}

/// Download a real text file without adding the commented examples as channels.
pub fn subscription_file_template(_req: Request, _ctx: Context) -> Response {
  text_file_response(channel_import.subscription_file_template())
}

/// Export the actual desired list, falling back to the active list on older installs.
pub fn export_subscription_channels(_req: Request, _ctx: Context) -> Response {
  case
    channel_import.read_desired_channels(
      ytdl_sub.layout_from_env().channels_file,
    )
  {
    Ok(channels) ->
      text_file_response(
        "# Your saved YouTube subscriptions\n# Importing this file adds channels; it never removes existing ones.\n\n"
        <> channel_import.render_channels(channels),
      )
    Error(message) ->
      templates.layout(
        "Export subscriptions",
        templates.error_page(
          500,
          "Cannot export saved subscriptions: " <> message,
        ),
      )
      |> html_response(500, _)
  }
}

fn text_file_response(content: String) -> Response {
  wisp.response(200)
  |> wisp.set_header("content-type", "text/plain; charset=utf-8")
  |> wisp.set_header("x-content-type-options", "nosniff")
  |> wisp.set_header("cache-control", "no-store")
  |> wisp.file_download_from_memory(
    "subscriptions.txt",
    bytes_tree.from_string(content),
  )
}

/// TXT imports use the existing additive desired-state update, never replacement.
pub fn upload_subscription_channels(req: Request, ctx: Context) -> Response {
  let req =
    req
    |> wisp.set_max_files_size(channel_import.subscription_file_max_bytes)
    |> wisp.set_max_body_size(8192)
  let response =
    wisp.require_form(req, fn(form_data) {
      let start_downloads = get_form_bool(form_data.values, "start_downloads")
      case form_data.files {
        [#("subscription_file", file)] ->
          case read_subscription_upload(file) {
            Ok(channels) ->
              save_added_channels(ctx, channels, start_downloads, True, None)
            Error(message) ->
              setup_upload_error(
                ctx,
                400,
                "The file was not imported",
                message,
                Some(start_downloads),
              )
          }
        _ ->
          setup_upload_error(
            ctx,
            400,
            "Choose a subscriptions file",
            "Choose one .txt file containing your YouTube links, then import it again.",
            Some(start_downloads),
          )
      }
    })
  case response.status {
    413 ->
      setup_upload_error(
        ctx,
        413,
        "The file is too large",
        "Use a subscriptions.txt file smaller than 256 KiB. No channels were imported.",
        None,
      )
    415 ->
      setup_upload_error(
        ctx,
        415,
        "Choose a subscriptions file",
        "Use the file picker to upload a UTF-8 .txt file.",
        None,
      )
    _ -> response
  }
}

fn setup_upload_error(
  ctx: Context,
  status_code: Int,
  title: String,
  message: String,
  start_downloads: Option(Bool),
) -> Response {
  render_jellyfin_setup_with_upload(
    ctx,
    status_code,
    Some(jellyfin_setup.Notice(jellyfin_setup.Failure, title, message)),
    None,
    Some(jellyfin_setup.UploadError(message, start_downloads)),
  )
}

fn read_subscription_upload(
  file: wisp.UploadedFile,
) -> Result(List(ytdl_sub.Channel), String) {
  case string.ends_with(string.lowercase(file.file_name), ".txt") {
    False ->
      Error(
        "Choose a .txt file. In Notepad, save your YouTube links as subscriptions.txt using UTF-8 encoding.",
      )
    True -> {
      use bytes <- result.try(
        simplifile.read_bits(file.path)
        |> result.map_error(fn(_) {
          "The uploaded file could not be read. Choose it again and retry."
        }),
      )
      use content <- result.try(
        bit_array.to_string(bytes)
        |> result.map_error(fn(_) {
          "Save this text file with UTF-8 encoding in Notepad, then import it again. No channels were imported."
        }),
      )
      channel_import.parse_subscription_file(content)
    }
  }
}

type ChannelSaveError {
  ChannelsNotSaved(String)
  ChannelsSavedButPaused(String)
}

/// Shared by onboarding and the Download forms: one saved list and scheduler.
fn persist_added_channels(
  ctx: Context,
  channels: List(ytdl_sub.Channel),
  start_downloads: Bool,
) -> Result(Int, ChannelSaveError) {
  use summary <- result.try(
    channel_import.add_desired_channels(
      channels,
      ytdl_sub.layout_from_env().channels_file,
    )
    |> result.map_error(ChannelsNotSaved),
  )
  use _ <- result.try(case start_downloads {
    True ->
      set_automatic_downloads(ctx, True)
      |> result.map_error(ChannelsSavedButPaused)
    False -> Ok(Nil)
  })
  case summary.added > 0, start_downloads, ctx.subscription_manager {
    True, _, _ -> reload_subscription_channels(ctx)
    False, True, Some(manager) ->
      process.send(manager, subscription_manager.Poll)
    _, _, _ -> Nil
  }
  Ok(summary.added)
}

fn save_added_channels(
  ctx: Context,
  channels: List(ytdl_sub.Channel),
  start_downloads: Bool,
  from_file: Bool,
  draft: Option(jellyfin_setup.Draft),
) -> Response {
  case persist_added_channels(ctx, channels, start_downloads) {
    Error(ChannelsNotSaved(message)) ->
      setup_error(
        ctx,
        500,
        "Your subscriptions could not be saved",
        message,
        draft,
      )
    Error(ChannelsSavedButPaused(message)) ->
      setup_error(
        ctx,
        503,
        "Subscriptions saved; downloads could not start",
        message
          <> " Your subscriptions are saved. You can use Start automatic downloads after restarting the app.",
        None,
      )
    Ok(added) -> {
      let notice = case from_file, start_downloads, added > 0 {
        True, True, _ -> "file-started"
        True, False, True -> "file-imported"
        True, False, False -> "nothing-new"
        False, True, _ -> "channel-started"
        False, False, True -> "channel-added"
        False, False, False -> "already-following"
      }
      redirect("/subscriptions?notice=" <> notice)
    }
  }
}

fn set_automatic_downloads(ctx: Context, enabled: Bool) -> Result(Nil, String) {
  use manager <- result.try(case ctx.subscription_manager {
    Some(manager) ->
      case process.subject_owner(manager) {
        Ok(_) -> Ok(manager)
        Error(_) ->
          Error(
            "The downloader is not running. Restart Video Puller and try again.",
          )
      }
    None ->
      Error(
        "The downloader is not running. Restart Video Puller and try again.",
      )
  })
  use current <- result.try(
    subscription_repo.get_config(ctx.db)
    |> result.map_error(fn(_) {
      "The download schedule could not be read. Try again."
    }),
  )
  let config =
    subscription_types.SubscriptionConfig(..current, enabled: enabled)
  use _ <- result.try(
    subscription_repo.update_config(ctx.db, config, get_timestamp())
    |> result.map_error(fn(_) {
      "The download schedule could not be saved. Try again."
    }),
  )
  process.send(manager, subscription_manager.UpdateConfig(config))
  Ok(Nil)
}

/// Enable the existing scheduler without resetting its saved interval or scope.
pub fn start_subscription_downloads(_req: Request, ctx: Context) -> Response {
  case
    channel_import.read_desired_channels(
      ytdl_sub.layout_from_env().channels_file,
    )
  {
    Error(message) ->
      setup_error(ctx, 400, "Check your saved channels", message, None)
    Ok([]) ->
      setup_error(
        ctx,
        400,
        "Add a channel first",
        "Paste a YouTube link or import your subscriptions.txt file above, then start downloads.",
        None,
      )
    Ok(_) ->
      case set_automatic_downloads(ctx, True) {
        Error(message) ->
          setup_error(ctx, 503, "Downloads could not start", message, None)
        Ok(_) -> {
          case ctx.subscription_manager {
            Some(manager) -> process.send(manager, subscription_manager.Poll)
            None -> Nil
          }
          redirect("/subscriptions?notice=downloads-started")
        }
      }
  }
}

/// Pausing scheduling leaves an active check to finish and preserves all files.
pub fn pause_subscription_downloads(_req: Request, ctx: Context) -> Response {
  case set_automatic_downloads(ctx, False) {
    Error(message) ->
      setup_error(
        ctx,
        503,
        "Automatic checks could not be paused",
        message,
        None,
      )
    Ok(_) -> redirect("/subscriptions?notice=downloads-paused")
  }
}

fn form_value(
  values: List(#(String, String)),
  key: String,
) -> Result(String, Nil) {
  values
  |> list.find(fn(pair) { pair.0 == key })
  |> result.map(fn(pair) { pair.1 })
}

fn reload_subscription_channels(ctx: Context) -> Nil {
  case ctx.subscription_manager {
    Some(manager) -> process.send(manager, subscription_manager.ReloadChannels)
    None -> Nil
  }
}

fn channel_import_error(message: String) -> Response {
  templates.layout("Channel import", templates.error_page(400, message))
  |> html_response(400, _)
}

fn enrich_seen_video(video: SeenVideo) -> SeenVideo {
  case string.starts_with(video.url, "file://") {
    False -> video
    True -> {
      let path = string.drop_start(video.url, 7)
      case simplifile.read(path <> ".info.json") {
        Error(_) -> video
        Ok(contents) ->
          case nfo.parse_info_json(contents) {
            Error(_) -> video
            Ok(metadata) ->
              SeenVideo(
                ..video,
                title: metadata.title,
                channel_name: prefer_option(
                  video.channel_name,
                  metadata.channel,
                ),
                duration_seconds: prefer_option(
                  video.duration_seconds,
                  metadata.duration,
                ),
                thumbnail_url: prefer_option(
                  video.thumbnail_url,
                  metadata.thumbnail,
                ),
                url: option.unwrap(metadata.webpage_url, video.url),
              )
          }
      }
    }
  }
}

fn prefer_option(current: Option(a), fallback: Option(a)) -> Option(a) {
  case current {
    Some(_) -> current
    None -> fallback
  }
}

/// Update subscription settings from form submission
pub fn update_subscription_config(req: Request, ctx: Context) -> Response {
  use form_data <- wisp.require_form(req)
  let current_settings = subscription_settings.load()
  let existing = case subscription_repo.get_config(ctx.db) {
    Ok(c) -> c
    Error(_) -> subscription_types.default_config()
  }
  let fields = {
    use interval <- result.try(form_bounded_int(
      form_data.values,
      "poll_interval_minutes",
      "Check interval",
      existing.poll_interval_minutes,
      1,
      10_080,
    ))
    use workers <- result.try(form_bounded_int(
      form_data.values,
      "workers",
      "Parallel channels",
      current_settings.workers,
      1,
      16,
    ))
    use days <- result.try(form_bounded_int(
      form_data.values,
      "days",
      "Download window",
      current_settings.days,
      0,
      365,
    ))
    Ok(#(interval, workers, days))
  }
  case fields {
    Error(message) ->
      case media_server.from_env() {
        Ok(media_server.Jellyfin) ->
          setup_error(
            ctx,
            400,
            "Check your download settings",
            message <> " Your saved schedule and preferences have not changed.",
            None,
          )
        _ ->
          templates.layout("Settings", templates.error_page(400, message))
          |> html_response(400, _)
      }
    Ok(#(interval, workers, days)) ->
      save_subscription_config(
        ctx,
        form_data.values,
        existing,
        interval,
        workers,
        days,
      )
  }
}

fn save_subscription_config(
  ctx: Context,
  values: List(#(String, String)),
  existing: subscription_types.SubscriptionConfig,
  poll_interval: Int,
  workers: Int,
  days: Int,
) -> Response {
  let new_config =
    subscription_types.SubscriptionConfig(
      enabled: get_form_bool(values, "enabled"),
      poll_interval_minutes: poll_interval,
      last_poll_at: existing.last_poll_at,
    )

  // Save config
  let timestamp = get_timestamp()
  case
    subscription_settings.save(
      workers,
      days,
      get_form_bool(values, "skip_restricted"),
    )
  {
    Error(err) -> {
      io.println("Failed to update subscription runtime settings: " <> err)
      templates.layout(
        "Error",
        templates.error_page(500, "Failed to update settings: " <> err),
      )
      |> html_response(500, _)
    }
    Ok(_) ->
      case subscription_repo.update_config(ctx.db, new_config, timestamp) {
        Ok(_) -> {
          // Notify subscription manager of config update
          case ctx.subscription_manager {
            Some(manager) -> {
              process.send(
                manager,
                subscription_manager.UpdateConfig(new_config),
              )
            }
            None -> Nil
          }

          io.println("Subscription config updated")
          redirect(to: case media_server.from_env() {
            Ok(media_server.Jellyfin) -> "/subscriptions?notice=settings-saved"
            _ -> "/subscriptions"
          })
        }
        Error(err) -> {
          io.println(
            "Failed to update subscription config: " <> string.inspect(err),
          )
          templates.layout(
            "Error",
            templates.error_page(500, "Failed to update settings"),
          )
          |> html_response(500, _)
        }
      }
  }
}

fn get_ytdlp_version() -> String {
  case shell.run("yt-dlp", ["--version"]) {
    Ok(shell.ShellResult(code, output, _)) if code == 0 -> {
      let version = string.trim(output)
      case string.is_empty(version) {
        True -> "unavailable"
        False -> version
      }
    }
    _ -> "unavailable"
  }
}

fn plex_library_url() -> Option(String) {
  case media_server.from_env() {
    Ok(media_server.Plex) -> configured_plex_library_url()
    Ok(media_server.Jellyfin) ->
      jellyfin.web_url(envoy.get("JELLYFIN_URL") |> result.unwrap(""))
    Error(_) -> None
  }
}

fn configured_plex_library_url() -> Option(String) {
  case envoy.get("PLEX_URL") {
    Ok(base_url) ->
      plex_library_url_for(
        base_url,
        optional_env("PLEX_MACHINE_ID"),
        optional_env("PLEX_SECTION_ID"),
      )
    Error(_) -> None
  }
}

/// Build the native Plex library route when its machine id is configured.
/// Without one, link to Plex Web itself instead of emitting an invalid route.
pub fn plex_library_url_for(
  raw_url: String,
  machine_id: Option(String),
  section_id: Option(String),
) -> Option(String) {
  let base = trim_trailing_slash(string.trim(raw_url))
  case string.is_empty(base) {
    True -> None
    False ->
      case machine_id, section_id {
        Some(machine), Some(section) -> {
          let machine = string.trim(machine)
          let section = string.trim(section)
          case string.is_empty(machine) || string.is_empty(section) {
            True -> Some(base <> "/web")
            False ->
              Some(
                base
                <> "/web/index.html#!/media/"
                <> machine
                <> "/com.plexapp.plugins.library?source="
                <> section,
              )
          }
        }
        _, _ -> Some(base <> "/web")
      }
  }
}

fn optional_env(name: String) -> Option(String) {
  case envoy.get(name) {
    Ok(value) -> Some(value)
    Error(_) -> None
  }
}

fn trim_trailing_slash(path: String) -> String {
  case string.ends_with(path, "/") {
    True -> trim_trailing_slash(string.drop_end(path, 1))
    False -> path
  }
}

/// Trigger a manual subscription poll
pub fn poll_subscriptions(_req: Request, ctx: Context) -> Response {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> poll_jellyfin_subscriptions(ctx)
    _ -> poll_legacy_subscriptions(ctx)
  }
}

fn poll_jellyfin_subscriptions(ctx: Context) -> Response {
  case subscription_repo.get_config(ctx.db) {
    Ok(config) if !config.enabled ->
      setup_error(
        ctx,
        400,
        "Automatic downloads are paused",
        "Use Start automatic downloads to enable your saved schedule and check your channels.",
        None,
      )
    Error(_) ->
      setup_error(
        ctx,
        503,
        "The download schedule could not be read",
        "Try again in a moment. Your saved channels have not changed.",
        None,
      )
    Ok(_) ->
      case ctx.subscription_manager {
        Some(manager) ->
          case process.subject_owner(manager) {
            Ok(_) -> {
              process.send(manager, subscription_manager.Poll)
              redirect("/subscriptions?notice=check-requested")
            }
            Error(_) ->
              setup_error(
                ctx,
                503,
                "The downloader is not running",
                "Restart Video Puller, then try again.",
                None,
              )
          }
        None ->
          setup_error(
            ctx,
            503,
            "The downloader is not running",
            "Restart Video Puller, then try again.",
            None,
          )
      }
  }
}

fn poll_legacy_subscriptions(ctx: Context) -> Response {
  case ctx.subscription_manager {
    Some(manager) -> {
      process.send(manager, subscription_manager.Poll)
      io.println("Manual subscription poll triggered")
      redirect(to: "/subscriptions")
    }
    None -> {
      io.println("Subscription manager not available")
      templates.layout(
        "Error",
        templates.error_page(500, "Subscription manager not running"),
      )
      |> html_response(500, _)
    }
  }
}

/// Get subscription status from manager
fn get_subscription_status(ctx: Context) -> SubscriptionStatus {
  case ctx.subscription_manager {
    Some(manager) -> {
      let reply_subject = process.new_subject()
      process.send(manager, subscription_manager.GetStatus(reply_subject))
      // Wait up to 5 seconds for response
      case process.receive(reply_subject, 5000) {
        Ok(status) -> status
        Error(_) -> default_subscription_status()
      }
    }
    None -> default_subscription_status()
  }
}

/// Default subscription status when manager unavailable
fn default_subscription_status() -> SubscriptionStatus {
  subscription_types.SubscriptionStatus(
    enabled: False,
    last_poll_at: None,
    next_poll_at: None,
    last_result: None,
    is_polling: False,
  )
}

/// Get boolean value from form data
fn get_form_bool(values: List(#(String, String)), key: String) -> Bool {
  case list.find(values, fn(pair) { pair.0 == key }) {
    Ok(#(_, value)) ->
      case value {
        "true" | "1" | "on" | "yes" -> True
        _ -> False
      }
    Error(_) -> False
  }
}

/// Get string value from form data with default
fn get_form_string(
  values: List(#(String, String)),
  key: String,
  default: String,
) -> String {
  case list.find(values, fn(pair) { pair.0 == key }) {
    Ok(#(_, value)) -> string.trim(value)
    Error(_) -> default
  }
}
