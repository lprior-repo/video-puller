/// The local Jellyfin landing page. Setup status comes from saved channels and
/// the downloader; it never claims that Jellyfin has connected or scanned files.
import domain/subscription_types.{
  type SubscriptionConfig, type SubscriptionStatus,
}
import engine/subscription_progress.{type Snapshot}
import engine/subscription_settings.{type Settings}
import engine/ytdl_sub.{type Channel}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import lustre/attribute.{attribute, class, href, name, type_}
import lustre/element.{type Element, text}
import lustre/element/html.{
  a, button, code, details, div, form, h1, h2, input, label, li, ol, p, script,
  section, span, strong, style, summary, ul,
}
import web/templates

pub type NoticeKind {
  Success
  Attention
  Failure
}

pub type Notice {
  Notice(kind: NoticeKind, title: String, message: String)
}

pub type Draft {
  Draft(url: String, label: String, start_downloads: Bool)
}

/// Request-local recovery state; no additional subscription state is persisted.
pub type UploadError {
  UploadError(message: String, start_downloads: Option(Bool))
}

pub type State {
  State(
    channels: Result(List(Channel), String),
    notice: Option(Notice),
    draft: Draft,
    scheduler_available: Bool,
    upload_error: Option(UploadError),
  )
}

pub fn page(
  config: SubscriptionConfig,
  status: SubscriptionStatus,
  library_dir: String,
  settings: Settings,
  ytdlp_version: String,
  jellyfin_url: Option(String),
  progress: List(Snapshot),
  library_count: Int,
  state: State,
) -> Element(a) {
  let channels = state.channels |> result.unwrap([])
  let first_run = state.channels == Ok([]) && library_count == 0
  div([class("jellyfin-setup")], [
    style([], styles()),
    div([class("setup-heading")], [
      div([], [
        p([class("setup-eyebrow")], [text("YOUR PERSONAL VIDEO LIBRARY")]),
        h1([], [
          text(case first_run {
            True -> "YouTube, ready for your Jellyfin."
            False -> "Your YouTube library"
          }),
        ]),
        p([class("setup-intro")], [
          text(case first_run {
            True ->
              "Follow a channel here, then add one folder in Jellyfin. Your videos will arrive with titles and artwork, ready to watch."
            False ->
              "Follow your favourite channels. Video Puller saves their videos for you to watch in Jellyfin."
          }),
        ]),
      ]),
      jellyfin_link(jellyfin_url),
    ]),
    case state.notice {
      Some(notice) -> notice_view(notice)
      None -> div([], [])
    },
    case state.channels {
      Error(message) ->
        notice_view(Notice(
          Failure,
          "Your saved channels could not be loaded",
          message <> ". Your existing list has not been replaced.",
        ))
      Ok(_) -> div([], [])
    },
    div([class("setup-grid")], [
      section(
        [
          class("setup-panel"),
          attribute("aria-labelledby", "add-channel-heading"),
        ],
        [
          p([class("setup-step")], [text("01 / FOLLOW A CHANNEL")]),
          h2([attribute("id", "add-channel-heading")], [
            text(case channels {
              [] -> "What would you like to watch?"
              _ -> "Add another channel"
            }),
          ]),
          p([class("setup-muted")], [
            text("Paste a public YouTube channel, playlist, or video link."),
          ]),
          add_channel_form(config, state.draft),
          subscriptions_file_form(config, channels != [], state.upload_error),
          saved_channels(channels),
        ],
      ),
      library_setup(library_dir, jellyfin_url),
    ]),
    section(
      [
        class("setup-downloads"),
        attribute("aria-labelledby", "download-status-heading"),
      ],
      [
        div([class("setup-section-heading")], [
          div([], [
            p([class("setup-step")], [text("03 / WATCH YOUR VIDEOS")]),
            h2([attribute("id", "download-status-heading")], [
              text("Download status"),
            ]),
          ]),
        ]),
        case state.scheduler_available {
          False ->
            notice_view(Notice(
              Attention,
              "The downloader is not available",
              "Your channels are saved locally. Restart Video Puller to resume downloading.",
            ))
          True -> div([], [])
        },
        live_fragment(status, progress, library_count, channels != []),
        p([class("setup-muted setup-watch-note")], [
          text(case channels, library_count {
            [], 0 ->
              "Add your first channel above to start building your library."
            _, 0 ->
              "The first video can take a few minutes. When it finishes, open Jellyfin. If it has not appeared yet, scan the YouTube library in Jellyfin."
            _, _ ->
              "Open Jellyfin to watch your videos. If a new download has not appeared yet, scan the YouTube library in Jellyfin."
          }),
        ]),
        templates.subscription_feed_placeholder(library_count),
      ],
    ),
    details(
      [class("setup-advanced"), attribute("id", "subscription-controls")],
      [
        summary([], [text("Schedule and advanced options")]),
        div([class("setup-advanced-body")], [
          templates.subscription_settings_form(config, settings),
          details([class("setup-replace")], [
            summary([], [text("Replace the entire channel list")]),
            templates.channel_import_form(),
          ]),
          p([class("setup-muted")], [text(templates.watched_cleanup_note())]),
          p([class("setup-muted setup-version")], [
            text("Downloader version: " <> ytdlp_version),
          ]),
        ]),
      ],
    ),
    script([], setup_script()),
    script([], templates.subscription_live_refresh_script()),
  ])
}

fn subscriptions_file_form(
  config: SubscriptionConfig,
  has_channels: Bool,
  error: Option(UploadError),
) -> Element(a) {
  let start_downloads = case error {
    Some(UploadError(_, Some(choice))) -> choice
    Some(_) -> False
    None -> !config.enabled
  }
  details(
    [
      class("setup-file-option"),
      attribute("id", "subscription-file-option"),
      case error {
        Some(_) -> attribute("open", "")
        None -> attribute("data-default-open", "false")
      },
    ],
    [
      summary([], [text("Use a subscriptions file")]),
      div([class("setup-file-content")], [
        p([class("setup-muted")], [
          text(
            "Use your existing channels.txt, or create a text file and edit it in Notepad. Add one YouTube URL per line, with an optional name:",
          ),
        ]),
        p([class("setup-file-example")], [
          code([], [text("My channel = https://www.youtube.com/@channel")]),
        ]),
        div([class("setup-file-links")], [
          a([href("/subscriptions/template.txt")], [
            text("Create subscriptions.txt"),
          ]),
          case has_channels {
            True ->
              a([href("/subscriptions/export.txt")], [
                text("Download my current list"),
              ])
            False -> span([], [])
          },
        ]),
        form(
          [
            attribute("method", "POST"),
            attribute("action", "/subscriptions/channels/upload"),
            attribute("enctype", "multipart/form-data"),
          ],
          [
            label([attribute("for", "subscription-file")], [
              text("Choose your text file"),
            ]),
            input([
              type_("file"),
              name("subscription_file"),
              attribute("id", "subscription-file"),
              attribute("accept", ".txt,text/plain"),
              attribute("required", ""),
              attribute("aria-describedby", case error {
                Some(_) -> "subscription-file-error subscription-file-help"
                None -> "subscription-file-help"
              }),
              case error {
                Some(_) -> attribute("aria-invalid", "true")
                None -> attribute("aria-invalid", "false")
              },
            ]),
            case error {
              Some(error) ->
                p(
                  [
                    class("setup-file-error"),
                    attribute("id", "subscription-file-error"),
                    attribute("tabindex", "-1"),
                  ],
                  [
                    text(
                      error.message
                      <> " Choose the corrected file and try again.",
                    ),
                  ],
                )
              None -> span([], [])
            },
            p([class("setup-muted")], [
              text(
                "Import adds to your saved channels. Existing entries stay, and duplicate URLs are skipped.",
              ),
            ]),
            case config.enabled {
              False ->
                label([class("setup-start-choice")], [
                  input([
                    type_("checkbox"),
                    name("start_downloads"),
                    attribute("id", "upload-start-downloads"),
                    attribute("value", "true"),
                    case start_downloads {
                      True -> attribute("checked", "")
                      False -> attribute("data-unchecked", "true")
                    },
                  ]),
                  span([], [text("Start automatic downloads after importing")]),
                ])
              True -> div([], [])
            },
            button([type_("submit"), class("setup-secondary")], [
              text("Import subscriptions.txt"),
            ]),
            p(
              [
                class("setup-file-limit"),
                attribute("id", "subscription-file-help"),
              ],
              [
                text(
                  "UTF-8 .txt files, up to 256 KiB. Lines starting with # are comments.",
                ),
              ],
            ),
          ],
        ),
      ]),
    ],
  )
}

/// Live controls reflect the real actor state. A paused schedule can still
/// have an active check, and a disabled scheduler cannot run a manual Poll.
pub fn live_fragment(
  status: SubscriptionStatus,
  progress: List(Snapshot),
  library_count: Int,
  has_channels: Bool,
) -> Element(a) {
  let title = case status.is_polling, status.enabled {
    True, True -> "Checking channels and downloading videos"
    True, False -> "Finishing the current check · future checks paused"
    False, True -> "Automatic downloads are enabled"
    False, False -> "Automatic downloads are paused"
  }
  div(
    [
      attribute("id", "subscription-live"),
      attribute("data-completed-count", int.to_string(library_count)),
    ],
    [
      div([class("setup-live-bar")], [
        div([], [
          p([class("setup-live-title")], [text(title)]),
          p([class("setup-muted")], [
            text(
              int.to_string(library_count)
              <> " completed videos in your library.",
            ),
          ]),
        ]),
        div([class("setup-live-actions")], [
          case status.enabled {
            True ->
              div([class("setup-live-actions")], [
                form(
                  [
                    attribute("method", "POST"),
                    attribute("action", "/subscriptions/poll"),
                  ],
                  [
                    button(
                      [
                        type_("submit"),
                        class("setup-secondary"),
                        case status.is_polling {
                          True -> attribute("disabled", "")
                          False -> attribute("data-ready", "true")
                        },
                      ],
                      [
                        text(case status.is_polling {
                          True -> "Checking…"
                          False -> "Check now"
                        }),
                      ],
                    ),
                  ],
                ),
                form(
                  [
                    attribute("method", "POST"),
                    attribute("action", "/subscriptions/pause"),
                  ],
                  [
                    button([type_("submit"), class("setup-text-button")], [
                      text("Pause automatic checks"),
                    ]),
                  ],
                ),
              ])
            False ->
              form(
                [
                  attribute("method", "POST"),
                  attribute("action", "/subscriptions/start"),
                ],
                [
                  button(
                    [
                      type_("submit"),
                      class("setup-primary"),
                      case has_channels {
                        True -> attribute("data-ready", "true")
                        False -> attribute("disabled", "")
                      },
                    ],
                    [
                      text(case has_channels {
                        True -> "Start automatic downloads"
                        False -> "Add a channel to start"
                      }),
                    ],
                  ),
                ],
              )
          },
        ]),
      ]),
      case status.last_result {
        Some(result) ->
          case result.errors {
            [] -> div([], [])
            errors ->
              details(
                [
                  class("setup-check-errors"),
                  attribute("data-live-details", "check-errors"),
                ],
                [
                  summary([], [
                    text(
                      "The last check needs attention · "
                      <> int.to_string(list.length(errors))
                      <> " issue(s)",
                    ),
                  ]),
                  p([], [
                    text(
                      "Completed downloads have been kept. Review the details below before checking again.",
                    ),
                  ]),
                  ul(
                    [],
                    errors
                      |> list.take(5)
                      |> list.map(fn(error) { li([], [text(error)]) }),
                  ),
                ],
              )
          }
        None -> div([], [])
      },
      templates.subscription_progress_summary(progress, status.is_polling),
    ],
  )
}

fn add_channel_form(config: SubscriptionConfig, draft: Draft) -> Element(a) {
  form(
    [
      class("setup-channel-form"),
      attribute("method", "POST"),
      attribute("action", "/subscriptions/channels/add"),
    ],
    [
      label([attribute("for", "channel-url")], [text("YouTube URL")]),
      input([
        type_("url"),
        name("channel_url"),
        attribute("id", "channel-url"),
        attribute("placeholder", "https://www.youtube.com/@channel"),
        attribute("value", draft.url),
        attribute("required", ""),
        attribute("maxlength", "2048"),
        attribute("autocomplete", "off"),
        attribute("spellcheck", "false"),
      ]),
      details(
        [
          class("setup-name-option"),
          case draft.label != "" {
            True -> attribute("open", "")
            False -> attribute("data-optional", "true")
          },
        ],
        [
          summary([], [text("Give it a name (optional)")]),
          label([attribute("for", "channel-label")], [text("Display name")]),
          input([
            type_("text"),
            name("channel_label"),
            attribute("id", "channel-label"),
            attribute("placeholder", "A name you will recognise"),
            attribute("value", draft.label),
            attribute("maxlength", "120"),
          ]),
        ],
      ),
      case config.enabled {
        False ->
          label(
            [class("setup-start-choice"), attribute("for", "start-downloads")],
            [
              input([
                type_("checkbox"),
                name("start_downloads"),
                attribute("id", "start-downloads"),
                attribute("value", "true"),
                case draft.start_downloads {
                  True -> attribute("checked", "")
                  False -> attribute("data-unchecked", "true")
                },
              ]),
              span([], [
                strong([], [text("Start automatic downloads")]),
                span([class("setup-choice-note")], [
                  text(
                    "Download now, then check for new videos "
                    <> schedule_description(config.poll_interval_minutes)
                    <> ".",
                  ),
                ]),
              ]),
            ],
          )
        True ->
          p([class("setup-muted")], [
            text("New channels start downloading automatically."),
          ])
      },
      button(
        [
          type_("submit"),
          class("setup-primary setup-add-button"),
          attribute("id", "add-channel-submit"),
        ],
        [
          text(case !config.enabled && draft.start_downloads {
            True -> "Add & start downloads"
            False -> "Add channel"
          }),
        ],
      ),
    ],
  )
}

fn saved_channels(channels: List(Channel)) -> Element(a) {
  case channels {
    [] -> div([], [])
    _ ->
      details([class("setup-saved-channels"), attribute("open", "")], [
        summary([], [
          text(
            "Following "
            <> int.to_string(list.length(channels))
            <> case channels {
              [_] -> " channel or playlist"
              _ -> " channels and playlists"
            },
          ),
        ]),
        ul(
          [],
          list.map(channels, fn(channel) {
            let title = case channel.label {
              Some(value) -> value
              None ->
                channel.url |> string.replace("https://www.youtube.com/", "")
            }
            li([], [
              span(
                [class("setup-channel-dot"), attribute("aria-hidden", "true")],
                [],
              ),
              a(
                [
                  href(channel.url),
                  attribute("target", "_blank"),
                  attribute("rel", "noopener noreferrer"),
                  attribute("title", channel.url),
                ],
                [text(title)],
              ),
              span([class("setup-saved-label")], [text("Saved")]),
            ])
          }),
        ),
      ])
  }
}

fn library_setup(
  library_dir: String,
  jellyfin_url: Option(String),
) -> Element(a) {
  section(
    [
      class("setup-panel setup-jellyfin-panel"),
      attribute("aria-labelledby", "jellyfin-setup-heading"),
    ],
    [
      p([class("setup-step")], [text("02 / ADD ONE FOLDER IN JELLYFIN")]),
      h2([attribute("id", "jellyfin-setup-heading")], [
        text("Make it your YouTube library"),
      ]),
      p([class("setup-muted")], [
        text(
          "Do this once in Jellyfin on this computer. Video Puller will keep the folder up to date.",
        ),
      ]),
      ol([class("setup-instructions")], [
        li([], [
          text("Open Jellyfin, then go to "),
          strong([], [text("Dashboard → Libraries → Add Media Library")]),
          text("."),
        ]),
        li([], [
          text("Choose "),
          strong([], [text("Shows")]),
          text(" as the content type and name the library "),
          strong([], [text("YouTube")]),
          text("."),
        ]),
        li([], [text("Add this folder and save your library:")]),
      ]),
      label(
        [class("setup-path-label"), attribute("for", "jellyfin-library-path")],
        [text("Your media library folder")],
      ),
      div([class("setup-path-row")], [
        input([
          type_("text"),
          attribute("id", "jellyfin-library-path"),
          attribute("value", library_dir),
          attribute("readonly", ""),
          attribute("spellcheck", "false"),
          attribute("dir", "ltr"),
        ]),
        button(
          [
            type_("button"),
            class("setup-secondary"),
            attribute("id", "copy-library-path"),
          ],
          [text("Copy path")],
        ),
      ]),
      p(
        [
          class("setup-copy-feedback"),
          attribute("id", "copy-path-feedback"),
          attribute("role", "status"),
          attribute("aria-live", "polite"),
        ],
        [text("This is the exact folder to add in Jellyfin.")],
      ),
      jellyfin_link(jellyfin_url),
      p([class("setup-muted setup-install-help")], [
        text("Need Jellyfin first? "),
        a(
          [
            href("https://jellyfin.org/docs/general/installation/windows/"),
            attribute("target", "_blank"),
            attribute("rel", "noopener noreferrer"),
          ],
          [text("Open the Windows setup guide")],
        ),
        text("."),
      ]),
      details([class("setup-library-tips")], [
        summary([], [text("A couple of library tips")]),
        p([], [
          text(
            "Jellyfin reads the local titles, descriptions and artwork. Disable online metadata downloaders for this library to avoid matching YouTube videos to TV shows.",
          ),
        ]),
        p([], [
          text(
            "You do not need a Jellyfin API key or plugin for this folder setup. This page shows download status; library setup is completed inside Jellyfin.",
          ),
        ]),
      ]),
    ],
  )
}

fn jellyfin_link(url: Option(String)) -> Element(a) {
  case url {
    Some(url) ->
      a(
        [
          href(url),
          class("setup-secondary setup-jellyfin-link"),
          attribute("target", "_blank"),
          attribute("rel", "noopener noreferrer"),
        ],
        [text("Open Jellyfin ↗")],
      )
    None ->
      p([class("setup-muted")], [
        text("Open the Jellyfin app to finish setting up your library."),
      ])
  }
}

fn notice_view(notice: Notice) -> Element(a) {
  let kind = case notice.kind {
    Success -> "success"
    Attention -> "attention"
    Failure -> "error"
  }
  div(
    [
      class("setup-notice setup-notice-" <> kind),
      attribute("role", case notice.kind {
        Failure -> "alert"
        _ -> "status"
      }),
    ],
    [strong([], [text(notice.title)]), p([], [text(notice.message)])],
  )
}

fn schedule_description(minutes: Int) -> String {
  case minutes {
    60 -> "every hour"
    1440 -> "once a day"
    value if value > 60 && value % 60 == 0 ->
      "every " <> int.to_string(value / 60) <> " hours"
    value -> "every " <> int.to_string(value) <> " minutes"
  }
}

fn setup_script() -> String {
  "
  (() => {
    if (window.location.hash === '#subscription-controls') {
      const settings = document.getElementById('subscription-controls');
      if (settings) settings.open = true;
    }
    const uploadError = document.getElementById('subscription-file-error');
    const uploadInput = document.getElementById('subscription-file');
    if (uploadError && uploadInput) uploadInput.focus();
    const checkbox = document.getElementById('start-downloads');
    const submit = document.getElementById('add-channel-submit');
    if (checkbox && submit) checkbox.addEventListener('change', () => {
      submit.textContent = checkbox.checked ? 'Add & start downloads' : 'Add channel';
    });
    const copy = document.getElementById('copy-library-path');
    const path = document.getElementById('jellyfin-library-path');
    const feedback = document.getElementById('copy-path-feedback');
    if (!copy || !path || !feedback) return;
    path.addEventListener('click', () => path.select());
    copy.addEventListener('click', async () => {
      try {
        if (!navigator.clipboard) throw new Error('clipboard unavailable');
        await navigator.clipboard.writeText(path.value);
        copy.textContent = 'Copied';
        feedback.textContent = 'Path copied. Paste it into the folder field in Jellyfin.';
      } catch (_) {
        path.focus(); path.select();
        copy.textContent = 'Copy path';
        feedback.textContent = 'Path selected. Press Ctrl+C (or Command+C) to copy it.';
      }
    });
  })();
  "
}

fn styles() -> String {
  "
  .jellyfin-setup { max-width: 1140px; margin: 0 auto; color: #e8eaf2; }
  .jellyfin-setup h1 { max-width: 680px; margin: 8px 0 12px; font-size: clamp(1.9rem, 3.2vw, 2.6rem); line-height: 1.15; letter-spacing: -.035em; }
  .jellyfin-setup h2 { margin: 8px 0 10px; font-size: 1.25rem; line-height: 1.3; letter-spacing: -.015em; }
  .setup-heading { display: flex; align-items: flex-start; justify-content: space-between; gap: 28px; margin-bottom: 30px; }
  .setup-eyebrow, .setup-step { color: #b5a8ec; font-size: .68rem; font-weight: 700; letter-spacing: .13em; }
  .setup-intro { max-width: 650px; color: #a8afbf; font-size: .97rem; line-height: 1.7; }
  .setup-muted { color: #a5adbe; font-size: .88rem; line-height: 1.65; }
  .setup-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 22px; margin-bottom: 34px; align-items: start; }
  .setup-panel { padding: 26px; background: #171d2b; border: 1px solid #30384b; border-radius: 14px; min-width: 0; }
  .setup-jellyfin-panel { background: #151b28; }
  .jellyfin-setup button, .jellyfin-setup input { font: inherit; }
  .jellyfin-setup button { cursor: pointer; }
  .jellyfin-setup input[type=url], .jellyfin-setup input[type=text] { display: block; width: 100%; min-width: 0; padding: 12px 13px; color: #f1f3fa; background: #0e1420; border: 1px solid #45506a; border-radius: 7px; font-size: .88rem; }
  .jellyfin-setup input::placeholder { color: #7c879d; }
  .jellyfin-setup input:focus-visible, .jellyfin-setup button:focus-visible, .jellyfin-setup a:focus-visible, .jellyfin-setup summary:focus-visible { outline: 3px solid #ac94f5; outline-offset: 3px; }
  .jellyfin-setup .setup-primary, .jellyfin-setup .setup-secondary { display: inline-flex; align-items: center; justify-content: center; padding: 11px 16px; border: 1px solid transparent; border-radius: 7px; font-size: .85rem; font-weight: 650; text-decoration: none; line-height: 1.3; text-transform: none; box-shadow: none; transform: none; }
  .jellyfin-setup .setup-primary { background: #b49aef; color: #171126; }
  .jellyfin-setup .setup-primary:hover { background: #c4b0f7; box-shadow: none; transform: none; }
  .jellyfin-setup .setup-primary:disabled:hover { background: #b49aef; }
  .jellyfin-setup .setup-secondary { background: #242c3e; color: #e6e8f3; border-color: #46506a; }
  .jellyfin-setup .setup-secondary:hover { background: #30394f; text-decoration: none; box-shadow: none; transform: none; }
  .setup-heading > .setup-jellyfin-link { flex-shrink: 0; margin-top: 8px; }
  .setup-channel-form { margin-top: 22px; }
  .setup-channel-form > label, .setup-name-option label { display: block; font-size: .82rem; font-weight: 600; margin-bottom: 8px; }
  .setup-name-option { margin: 13px 0 19px; color: #acb5c9; font-size: .8rem; }
  .setup-name-option summary, .setup-library-tips summary { cursor: pointer; }
  .setup-name-option label { margin-top: 12px; }
  .setup-channel-form .setup-start-choice { display: flex; align-items: flex-start; gap: 10px; font-size: .84rem; line-height: 1.5; margin: 20px 0; cursor: pointer; }
  .setup-start-choice input { flex-shrink: 0; width: 17px; height: 17px; margin-top: 3px; accent-color: #b49aef; }
  .setup-choice-note { display: block; color: #9ca7bc; font-size: .77rem; font-weight: 400; margin-top: 3px; }
  .setup-add-button { width: 100%; margin-top: 7px; }
  .setup-file-option { margin-top: 18px; color: #b8c3d9; font-size: .82rem; }
  .setup-file-option > summary { cursor: pointer; }
  .setup-file-content { padding-top: 14px; }
  .setup-file-example { margin: 12px 0; padding: 10px; background: #0e1420; border-radius: 6px; overflow-wrap: anywhere; font-size: .72rem; }
  .setup-file-links { display: flex; flex-wrap: wrap; gap: 12px; font-size: .78rem; margin: 14px 0 20px; }
  .setup-file-links a { color: #c7b5f4; }
  .setup-file-content label { display: block; margin: 10px 0 7px; }
  .setup-file-content input[type=file] { display: block; width: 100%; font-size: .78rem; margin-bottom: 12px; }
  .setup-file-content .setup-start-choice { display: flex; align-items: flex-start; gap: 9px; margin: 14px 0; }
  .setup-file-limit { font-size: .68rem; color: #8f9bb3; margin-top: 10px; }
  .setup-file-error { margin: 10px 0; padding: 10px 12px; border-left: 3px solid #d99aa6; background: #35222b; color: #f0bec8; line-height: 1.6; }
  .setup-file-error:focus { outline: 2px solid #d99aa6; outline-offset: 3px; }
  .setup-saved-channels { margin-top: 25px; padding-top: 18px; border-top: 1px solid #30384b; }
  .setup-saved-channels summary { cursor: pointer; font-size: .82rem; color: #bdc6d9; }
  .setup-saved-channels ul { list-style: none; margin-top: 12px; max-height: 230px; overflow: auto; }
  .setup-saved-channels li { display: flex; align-items: center; gap: 9px; padding: 9px 0; font-size: .82rem; }
  .setup-saved-channels a { color: #e0e5f0; overflow-wrap: anywhere; }
  .setup-channel-dot { width: 6px; height: 6px; border-radius: 50%; background: #8bbdad; flex-shrink: 0; }
  .setup-saved-label { margin-left: auto; color: #98b6ad; font-size: .68rem; white-space: nowrap; }
  .setup-instructions { margin: 20px 0 17px; padding-left: 21px; color: #c8cfdd; font-size: .85rem; }
  .setup-instructions li { padding-left: 3px; margin: 12px 0; line-height: 1.65; }
  .setup-instructions strong { color: #e8ebf5; font-weight: 600; }
  .setup-path-label { display: block; margin-bottom: 7px; color: #aeb8cb; font-size: .76rem; }
  .setup-path-row { display: flex; gap: 8px; }
  .setup-path-row input { font-family: ui-monospace, SFMono-Regular, Consolas, monospace !important; font-size: .76rem !important; }
  .setup-path-row button { flex-shrink: 0; font-size: .76rem; }
  .setup-copy-feedback { min-height: 34px; margin: 8px 0 12px; font-size: .72rem; line-height: 1.55; color: #9eacc4; }
  .setup-install-help { margin-top: 13px; font-size: .76rem; }
  .setup-install-help a { color: #c7b5f4; }
  .setup-library-tips { margin-top: 20px; padding-top: 17px; border-top: 1px solid #30384b; font-size: .78rem; color: #9faac0; }
  .setup-library-tips p { margin-top: 10px; line-height: 1.65; }
  .setup-notice { border: 1px solid #465873; background: #1b293c; border-radius: 9px; padding: 14px 18px; margin-bottom: 22px; font-size: .86rem; }
  .setup-notice p { margin-top: 4px; color: #bfcbdf; line-height: 1.55; }
  .setup-notice-success { border-color: #3b665b; background: #192c2b; }
  .setup-notice-success strong { color: #ace2cd; }
  .setup-notice-attention { border-color: #71603c; background: #2c281f; }
  .setup-notice-attention strong { color: #e8d39e; }
  .setup-notice-error { border-color: #87575f; background: #35222b; }
  .setup-notice-error strong { color: #f0b7c1; }
  .setup-section-heading { display: flex; align-items: center; justify-content: space-between; gap: 20px; margin-bottom: 16px; }
  .setup-live-bar { display: flex; align-items: center; justify-content: space-between; gap: 18px; padding: 20px 22px; border: 1px solid #343e54; border-radius: 11px; background: #171e2d; }
  .setup-live-title { font-size: .92rem; font-weight: 600; margin-bottom: 4px; }
  .setup-live-actions { display: flex; flex-wrap: wrap; align-items: center; gap: 9px; }
  .jellyfin-setup .setup-text-button { background: none; border: 0; color: #b4bfd3; font-size: .77rem; padding: 10px; text-transform: none; box-shadow: none; }
  .jellyfin-setup .setup-text-button:hover { background: none; color: #fff; text-decoration: underline; box-shadow: none; transform: none; }
  .jellyfin-setup button:disabled { cursor: default; opacity: .55; }
  .setup-check-errors { margin: 14px 0; padding: 13px 17px; border-radius: 8px; background: #32252b; color: #e3b7be; font-size: .82rem; }
  .setup-check-errors summary { cursor: pointer; }
  .setup-check-errors p { margin-top: 10px; }
  .setup-check-errors li { margin: 8px 0 8px 18px; overflow-wrap: anywhere; }
  .setup-watch-note { margin: 12px 0 24px; max-width: 820px; }
  .setup-advanced { margin-top: 30px; border-top: 1px solid #333c51; padding-top: 20px; }
  .setup-advanced > summary { cursor: pointer; color: #b3bed1; font-size: .85rem; }
  .setup-advanced-body { margin-top: 20px; }
  .setup-replace { margin: 24px 0; font-size: .85rem; }
  .setup-replace > summary { cursor: pointer; color: #c9b3ad; }
  .setup-version { margin-top: 10px; font-size: .74rem; }
  @media (max-width: 1050px) { .setup-grid { grid-template-columns: 1fr; } .setup-heading { gap: 16px; } }
  @media (max-width: 600px) { .setup-heading { flex-direction: column; } .setup-panel { padding: 20px; } .setup-section-heading, .setup-live-bar { align-items: flex-start; flex-direction: column; } .setup-path-row { flex-wrap: wrap; } .setup-path-row input { flex: 1 1 100%; } }
  "
}
