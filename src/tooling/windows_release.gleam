import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import infra/platform
import simplifile
import tooling/system

pub type Github {
  Github(
    request: fn(String, Option(Json)) -> Result(Option(Dynamic), String),
    command: fn(List(String)) -> Result(String, String),
  )
}

type Release {
  Release(id: Int, tag: String, draft: Bool, preview: Bool, assets: List(Asset))
}

type Asset {
  Asset(name: String, digest: String)
}

const setup_name = "VideoPuller-Setup.exe"

const checksum_name = "VideoPuller-Setup.exe.sha256"

pub fn github(directory: String) -> Github {
  Github(
    request: fn(endpoint, payload) {
      case payload {
        None -> api_command(["api", endpoint], directory, True)
        Some(body) -> {
          use temporary <- result.try(system.temp_directory(
            "vp-release-request-",
          ))
          system.protect(
            fn() {
              let path = platform.join(temporary, "request.json")
              use _ <- result.try(system.atomic_write(
                path,
                json.to_string(body),
              ))
              api_command(
                ["api", endpoint, "--method", "POST", "--input", path],
                directory,
                False,
              )
            },
            fn() {
              let _ = system.remove_tree(temporary)
              Nil
            },
          )
        }
      }
    },
    command: fn(arguments) {
      use response <- result.try(system.run(
        "gh",
        arguments,
        directory,
        "",
        300_000,
      ))
      case response.exit_code {
        0 -> Ok(response.output)
        _ ->
          Error("GitHub CLI failed: " <> string.slice(response.output, 0, 2000))
      }
    },
  )
}

fn api_command(
  arguments: List(String),
  directory: String,
  allow_missing: Bool,
) -> Result(Option(Dynamic), String) {
  use response <- result.try(system.run("gh", arguments, directory, "", 300_000))
  case response.exit_code {
    0 ->
      json.parse(response.output, decode.dynamic)
      |> result.map(Some)
      |> result.replace_error("GitHub returned invalid JSON")
    _ ->
      case allow_missing && string.contains(response.output, "(HTTP 404)") {
        True -> Ok(None)
        False ->
          Error("GitHub API failed: " <> string.slice(response.output, 0, 2000))
      }
  }
}

pub fn publish(
  repository: String,
  commit: String,
  directory: String,
  github: Github,
) -> Result(String, String) {
  use _ <- result.try(validate_identity(repository, commit))
  use _ <- result.try(validate_artifact(directory))
  let tag = "windows-" <> string.slice(commit, 0, 12)
  let root = "repos/" <> repository
  use existing <- result.try(tag_commit(github, root, tag))
  use target <- result.try(case existing {
    Some(value) -> Ok(Some(value))
    None -> {
      use _ <- result.try(github.request(
        root <> "/git/refs",
        Some(
          json.object([
            #("ref", json.string("refs/tags/" <> tag)),
            #("sha", json.string(commit)),
          ]),
        ),
      ))
      tag_commit(github, root, tag)
    }
  })
  use _ <- result.try(case target == Some(commit) {
    True -> Ok(Nil)
    False ->
      Error(
        "Refusing to move or reuse a Windows release tag for a different commit",
      )
  })
  use found <- result.try(find_release(github, repository, root, tag))
  use value <- result.try(case found {
    Some(value) -> Ok(value)
    None -> {
      use created <- result.try(github.request(
        root <> "/releases",
        Some(
          json.object([
            #("tag_name", json.string(tag)),
            #("target_commitish", json.string(commit)),
            #("name", json.string("Video Puller for Windows")),
            #("prerelease", json.bool(True)),
            #("draft", json.bool(True)),
            #("body", json.string(release_notes(repository, commit))),
          ]),
        ),
      ))
      option_value(created, "GitHub did not create the draft release")
    }
  })
  use release <- result.try(read_release(value))
  use _ <- result.try(case release.tag == tag && release.preview {
    True -> Ok(Nil)
    False ->
      Error("Existing release does not match this immutable Windows preview")
  })
  use _ <- result.try(
    list.try_each([setup_name, checksum_name], fn(name) {
      ensure_asset(github, repository, directory, release, name)
    }),
  )
  use _ <- result.try(case release.draft {
    False -> Ok(Nil)
    True -> {
      use completed <- result.try(github.request(
        root <> "/releases/" <> int.to_string(release.id),
        None,
      ))
      use completed <- result.try(option_value(
        completed,
        "The draft release disappeared",
      ))
      use completed <- result.try(read_release(completed))
      use _ <- result.try(
        list.try_each([setup_name, checksum_name], fn(name) {
          use hash <- result.try(system.sha256(platform.join(directory, name)))
          case
            list.find(completed.assets, fn(asset) {
              asset.name == name && asset.digest == "sha256:" <> hash
            })
          {
            Ok(_) -> Ok(Nil)
            Error(_) ->
              Error(
                "Release asset verification failed; release remains a draft: "
                <> name,
              )
          }
        }),
      )
      github.command([
        "release",
        "edit",
        tag,
        "--repo",
        repository,
        "--draft=false",
      ])
      |> result.map(fn(_) { Nil })
    }
  })
  Ok(
    "https://github.com/"
    <> repository
    <> "/releases/download/"
    <> tag
    <> "/"
    <> setup_name,
  )
}

pub fn validate_identity(
  repository: String,
  commit: String,
) -> Result(Nil, String) {
  let repository_valid = case string.split(repository, "/") {
    [owner, name] ->
      owner != ""
      && name != ""
      && list.all([owner, name], fn(part) {
        string.to_graphemes(part)
        |> list.all(fn(character) {
          string.contains(
            "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_.-",
            character,
          )
        })
      })
    _ -> False
  }
  case repository_valid, valid_hash(commit, 40) {
    False, _ -> Error("Invalid GitHub repository")
    _, False -> Error("An exact source commit is required")
    True, True -> Ok(Nil)
  }
}

pub fn valid_hash(value: String, length: Int) -> Bool {
  string.length(value) == length
  && list.all(string.to_graphemes(value), fn(character) {
    string.contains("0123456789abcdef", character)
  })
}

pub fn validate_artifact(directory: String) -> Result(Nil, String) {
  use names <- result.try(
    simplifile.read_directory(directory)
    |> result.replace_error("Cannot read the tested artifact directory"),
  )
  use _ <- result.try(
    case
      list.sort(names, string.compare)
      == list.sort([setup_name, checksum_name], string.compare)
    {
      True -> Ok(Nil)
      False ->
        Error(
          "The tested artifact must contain exactly the EXE and its checksum",
        )
    },
  )
  use checksum <- result.try(
    simplifile.read(platform.join(directory, checksum_name))
    |> result.replace_error("Cannot read Setup checksum"),
  )
  use hash <- result.try(system.sha256(platform.join(directory, setup_name)))
  case string.trim(checksum) == hash <> "  " <> setup_name {
    True -> Ok(Nil)
    False -> Error("Setup checksum does not match the tested artifact")
  }
}

fn ensure_asset(
  github: Github,
  repository: String,
  directory: String,
  release: Release,
  name: String,
) -> Result(Nil, String) {
  let local = platform.join(directory, name)
  case list.any(release.assets, fn(asset) { asset.name == name }) {
    True -> {
      use temporary <- result.try(system.temp_directory("vp-existing-release-"))
      system.protect(
        fn() {
          use _ <- result.try(
            github.command([
              "release",
              "download",
              release.tag,
              "--repo",
              repository,
              "--pattern",
              name,
              "--dir",
              temporary,
            ]),
          )
          use previous <- result.try(
            system.sha256(platform.join(temporary, name)),
          )
          use current <- result.try(system.sha256(local))
          case previous == current {
            True -> Ok(Nil)
            False ->
              Error("Refusing to replace existing release asset: " <> name)
          }
        },
        fn() {
          let _ = system.remove_tree(temporary)
          Nil
        },
      )
    }
    False ->
      case release.draft {
        False ->
          Error(
            "Published release is missing an asset; refusing to modify it: "
            <> name,
          )
        True ->
          github.command([
            "release",
            "upload",
            release.tag,
            local,
            "--repo",
            repository,
          ])
          |> result.map(fn(_) { Nil })
      }
  }
}

fn tag_commit(
  github: Github,
  root: String,
  tag: String,
) -> Result(Option(String), String) {
  use reference <- result.try(github.request(
    root <> "/git/ref/tags/" <> tag,
    None,
  ))
  case reference {
    None -> Ok(None)
    Some(value) -> resolve_tag(github, root, value, 8) |> result.map(Some)
  }
}

fn find_release(
  github: Github,
  repository: String,
  root: String,
  tag: String,
) -> Result(Option(Dynamic), String) {
  use published <- result.try(github.request(
    root <> "/releases/tags/" <> tag,
    None,
  ))
  case published {
    Some(_) -> Ok(published)
    None -> {
      // REST's tag endpoint excludes drafts. GraphQL resolves the exact pending
      // tag without scanning a paginated release list.
      let assert [owner, name] = string.split(repository, "/")
      use response <- result.try(github.request(
        "graphql",
        Some(
          json.object([
            #(
              "query",
              json.string(
                "query($owner: String!, $name: String!, $tag: String!) { repository(owner: $owner, name: $name) { release(tagName: $tag) { databaseId } } }",
              ),
            ),
            #(
              "variables",
              json.object([
                #("owner", json.string(owner)),
                #("name", json.string(name)),
                #("tag", json.string(tag)),
              ]),
            ),
          ]),
        ),
      ))
      use response <- result.try(option_value(
        response,
        "GitHub did not return the draft release lookup",
      ))
      use id <- result.try(
        decode.run(
          response,
          decode.at(
            ["data", "repository", "release"],
            decode.optional(decode.at(["databaseId"], decode.int)),
          ),
        )
        |> result.replace_error("Invalid GitHub draft release lookup"),
      )
      case id {
        None -> Ok(None)
        Some(id) -> {
          use draft <- result.try(github.request(
            root <> "/releases/" <> int.to_string(id),
            None,
          ))
          option_value(draft, "The existing draft release disappeared")
          |> result.map(Some)
        }
      }
    }
  }
}

fn resolve_tag(
  github: Github,
  root: String,
  value: Dynamic,
  remaining: Int,
) -> Result(String, String) {
  let decoder =
    decode.at(["object"], {
      use kind <- decode.field("type", decode.string)
      use sha <- decode.field("sha", decode.string)
      decode.success(#(kind, sha))
    })
  use target <- result.try(
    decode.run(value, decoder)
    |> result.replace_error("Invalid GitHub tag object"),
  )
  case target {
    #("commit", sha) -> Ok(sha)
    #("tag", sha) if remaining > 0 -> {
      use next <- result.try(github.request(root <> "/git/tags/" <> sha, None))
      use next <- result.try(option_value(next, "Annotated tag disappeared"))
      resolve_tag(github, root, next, remaining - 1)
    }
    _ -> Error("Release tag does not resolve to a commit")
  }
}

fn read_release(value: Dynamic) -> Result(Release, String) {
  let asset = {
    use name <- decode.field("name", decode.string)
    use digest <- decode.optional_field(
      "digest",
      None,
      decode.optional(decode.string),
    )
    decode.success(Asset(name, option.unwrap(digest, "")))
  }
  let decoder = {
    use id <- decode.field("id", decode.int)
    use tag <- decode.field("tag_name", decode.string)
    use draft <- decode.field("draft", decode.bool)
    use preview <- decode.field("prerelease", decode.bool)
    use assets <- decode.field("assets", decode.list(asset))
    decode.success(Release(id, tag, draft, preview, assets))
  }
  decode.run(value, decoder)
  |> result.replace_error("Invalid GitHub release metadata")
}

fn option_value(value: Option(a), error: String) -> Result(a, String) {
  case value {
    Some(value) -> Ok(value)
    None -> Error(error)
  }
}

fn release_notes(repository: String, commit: String) -> String {
  "## Install\n\nDownload **VideoPuller-Setup.exe** and open it. Choose your video folder, optionally install Jellyfin using its official wizard, and click **Open Video Puller** when setup finishes.\n\n"
  <> "Updates and uninstall preserve your channels, history, settings, and media. The application installer is not code-signed.\n\n"
  <> "[Setup guide](https://github.com/"
  <> repository
  <> "/blob/"
  <> commit
  <> "/docs/WINDOWS.md) · "
  <> "[Source commit](https://github.com/"
  <> repository
  <> "/commit/"
  <> commit
  <> ")\n\nSource commit: `"
  <> commit
  <> "`\n"
}
