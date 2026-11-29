import acceptance/support/runner
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system
import tooling/windows_release as release

const commit = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const tag = "windows-aaaaaaaaaaaa"

const exe = "VideoPuller-Setup.exe"

const checksum = "VideoPuller-Setup.exe.sha256"

pub fn main() {
  runner.run([
    #(
      "Recover an incomplete draft",
      partial_draft_recovers_only_after_both_assets_are_verified_test,
    ),
    #(
      "Keep a published release immutable",
      published_release_with_missing_asset_is_not_modified_test,
    ),
    #(
      "Reject an asset with different bytes",
      existing_asset_with_different_bytes_is_never_replaced_test,
    ),
    #("Never move an existing tag", tag_for_another_commit_is_not_moved_test),
    #(
      "Reject a changed installer",
      modified_artifact_fails_before_any_github_action_test,
    ),
  ])
}

fn with_fixture(scenario: fn(String, String, release.Github) -> Nil) {
  let root = system.temp_directory("vp-gleam-release-") |> should.be_ok
  system.protect(
    fn() {
      let directory = platform.join(root, "artifact")
      simplifile.create_directory(directory) |> should.be_ok
      simplifile.create_directory(platform.join(root, "assets")) |> should.be_ok
      simplifile.write(platform.join(directory, exe), "tested setup executable")
      |> should.be_ok
      let hash = system.sha256(platform.join(directory, exe)) |> should.be_ok
      simplifile.write(
        platform.join(directory, checksum),
        hash <> "  " <> exe <> "\n",
      )
      |> should.be_ok
      simplifile.copy_file(
        platform.join(directory, exe),
        platform.join(root, "assets/" <> exe),
      )
      |> should.be_ok
      scenario(root, directory, fake_github(root))
    },
    fn() {
      let _ = system.remove_tree(root)
      Nil
    },
  )
}

fn fake_github(root: String) -> release.Github {
  release.Github(
    request: fn(endpoint, payload) {
      let response = case endpoint {
        "graphql" -> {
          let assert Some(payload) = payload
          let assert Ok(variables) =
            json.parse(
              json.to_string(payload),
              decode.at(["variables"], {
                use owner <- decode.field("owner", decode.string)
                use name <- decode.field("name", decode.string)
                use tag <- decode.field("tag", decode.string)
                decode.success(#(owner, name, tag))
              }),
            )
          variables |> should.equal(#("owner", "project", tag))
          Some(
            json.object([
              #(
                "data",
                json.object([
                  #(
                    "repository",
                    json.object([
                      #("release", json.object([#("databaseId", json.int(42))])),
                    ]),
                  ),
                ]),
              ),
            ]),
          )
        }
        _ -> {
          payload |> should.equal(None)
          case string.contains(endpoint, "/git/ref/tags/") {
            True ->
              Some(
                json.object([
                  #(
                    "object",
                    json.object([
                      #("type", json.string("commit")),
                      #("sha", json.string(commit)),
                    ]),
                  ),
                ]),
              )
            False -> {
              let published =
                simplifile.is_file(platform.join(root, "published"))
                |> result.unwrap(False)
              case string.contains(endpoint, "/releases/tags/") {
                True if !published -> None
                True -> Some(metadata(root))
                False -> {
                  string.ends_with(endpoint, "/releases/42") |> should.be_true
                  Some(metadata(root))
                }
              }
            }
          }
        }
      }
      Ok(
        option.map(response, fn(value) {
          json.parse(json.to_string(value), decode.dynamic) |> should.be_ok
        }),
      )
    },
    command: fn(arguments) {
      case arguments {
        [
          "release",
          "download",
          _,
          "--repo",
          _,
          "--pattern",
          name,
          "--dir",
          directory,
        ] -> {
          record(root, "download")
          simplifile.copy_file(
            platform.join(root, "assets/" <> name),
            platform.join(directory, name),
          )
          |> should.be_ok
        }
        ["release", "upload", _, source, "--repo", _] -> {
          record(root, "upload")
          let destination =
            platform.join(root, "assets/" <> platform.basename(source))
          simplifile.is_file(destination)
          |> result.unwrap(False)
          |> should.be_false
          simplifile.copy_file(source, destination) |> should.be_ok
        }
        ["release", "edit", _, "--repo", _, "--draft=false"] -> {
          record(root, "publish")
          let assets =
            simplifile.read_directory(platform.join(root, "assets"))
            |> should.be_ok
          list.sort(assets, string.compare)
          |> should.equal(list.sort([exe, checksum], string.compare))
          simplifile.write(platform.join(root, "published"), "yes")
          |> should.be_ok
        }
        _ -> panic as "Unexpected GitHub mutation"
      }
      Ok("")
    },
  )
}

fn metadata(root: String) -> json.Json {
  let assets =
    simplifile.read_directory(platform.join(root, "assets")) |> should.be_ok
  let draft =
    !{
      simplifile.is_file(platform.join(root, "published"))
      |> result.unwrap(False)
    }
  json.object([
    #("id", json.int(42)),
    #("tag_name", json.string(tag)),
    #("draft", json.bool(draft)),
    #("prerelease", json.bool(True)),
    #(
      "assets",
      json.array(assets, fn(name) {
        let hash =
          system.sha256(platform.join(root, "assets/" <> name)) |> should.be_ok
        json.object([
          #("name", json.string(name)),
          #("digest", json.string("sha256:" <> hash)),
        ])
      }),
    ),
  ])
}

fn record(root: String, action: String) {
  let file = platform.join(root, "commands")
  let before = simplifile.read(file) |> result.unwrap("")
  simplifile.write(file, before <> action <> "\n") |> should.be_ok
}

pub fn partial_draft_recovers_only_after_both_assets_are_verified_test() {
  with_fixture(fn(root, directory, github) {
    release.publish("owner/project", commit, directory, github)
    |> should.be_ok
    |> should.equal(
      "https://github.com/owner/project/releases/download/" <> tag <> "/" <> exe,
    )
    simplifile.read(platform.join(root, "commands"))
    |> should.equal(Ok("download\nupload\npublish\n"))
    simplifile.is_file(platform.join(root, "published"))
    |> should.equal(Ok(True))
  })
}

pub fn published_release_with_missing_asset_is_not_modified_test() {
  with_fixture(fn(root, directory, github) {
    simplifile.write(platform.join(root, "published"), "yes") |> should.be_ok
    release.publish("owner/project", commit, directory, github)
    |> should.be_error
    |> string.contains("refusing to modify")
    |> should.be_true
    simplifile.read(platform.join(root, "commands"))
    |> should.equal(Ok("download\n"))
  })
}

pub fn existing_asset_with_different_bytes_is_never_replaced_test() {
  with_fixture(fn(root, directory, github) {
    simplifile.write(platform.join(root, "assets/" <> exe), "different setup")
    |> should.be_ok
    release.publish("owner/project", commit, directory, github)
    |> should.be_error
    |> string.contains("Refusing to replace")
    |> should.be_true
    simplifile.read(platform.join(root, "commands"))
    |> should.equal(Ok("download\n"))
    simplifile.is_file(platform.join(root, "published"))
    |> should.equal(Ok(False))
  })
}

pub fn tag_for_another_commit_is_not_moved_test() {
  with_fixture(fn(_, directory, _) {
    let github =
      release.Github(
        request: fn(_, payload) {
          payload |> should.equal(None)
          Ok(Some(
            json.parse(
              "{\"object\":{\"type\":\"commit\",\"sha\":\"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\"}}",
              decode.dynamic,
            )
            |> should.be_ok,
          ))
        },
        command: fn(_) { panic as "A mismatched tag must not mutate GitHub" },
      )
    release.publish("owner/project", commit, directory, github)
    |> should.be_error
    |> string.contains("different commit")
    |> should.be_true
  })
}

pub fn modified_artifact_fails_before_any_github_action_test() {
  with_fixture(fn(_, directory, _) {
    simplifile.write(platform.join(directory, exe), "changed after testing")
    |> should.be_ok
    let github =
      release.Github(
        request: fn(_, _) {
          panic as "A corrupt artifact must not contact GitHub"
        },
        command: fn(_) { panic as "A corrupt artifact must not contact GitHub" },
      )
    release.publish("owner/project", commit, directory, github)
    |> should.be_error
    |> string.contains("checksum")
    |> should.be_true
  })
}
