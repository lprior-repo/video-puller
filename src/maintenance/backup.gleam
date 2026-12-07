/// Export and restore a media-free, encrypted copy of the managed app state.
import deployment/checks.{type Installation}
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import simplifile
import tooling/system

const names = [
  "database.sqlite",
  "channels.txt",
  "desired-channels.txt",
  "channel_ids.txt",
  "archive.txt",
  "playback-history",
  "recovery-state",
]

pub fn key_path(installation: Installation) -> String {
  installation.app <> "/maintenance/recovery-key"
}

pub fn today() -> String {
  string.slice(system.utc_timestamp(), 0, 10)
}

pub fn offsite_status(installation: Installation) -> Result(json.Json, String) {
  let receipt = installation.app <> "/maintenance/offsite-receipt.json"
  let ready = case simplifile.read(receipt) {
    Ok(body) -> string.starts_with(body, today() <> "\n")
    Error(_) -> False
  }
  Ok(json.object([#("verified_today", json.bool(ready))]))
}

pub fn acknowledge_offsite(
  installation: Installation,
  checksum: String,
) -> Result(json.Json, String) {
  let root = installation.app <> "/maintenance"
  let filename =
    root <> "/outbound/video-puller-state-" <> today() <> ".tar.gz.gpg"
  use actual <- result.try(system.sha256(filename))
  case actual == checksum {
    False -> Error("Offsite receipt does not match today's encrypted artifact")
    True -> {
      use _ <- result.try(system.atomic_write(
        root <> "/offsite-receipt.json",
        today() <> "\n" <> checksum <> "\n",
      ))
      Ok(json.object([#("verified_today", json.bool(True))]))
    }
  }
}

pub fn build(installation: Installation) -> Result(json.Json, String) {
  use _ <- result.try(checks.verify_storage(installation))
  use stage <- result.try(system.temp_directory("video-puller-backup-"))
  system.protect(
    fn() {
      let snapshot = stage <> "/snapshot"
      use _ <- result.try(system.private_directory(snapshot))
      use _ <- result.try(collect(installation, snapshot))
      let archive = stage <> "/state.tar.gz"
      use _ <- result.try(system.checked(
        "tar",
        ["-czf", archive, "-C", snapshot, "."],
        "",
        60_000,
      ))
      let day = today()
      let target = installation.app <> "/maintenance/outbound"
      use _ <- result.try(system.private_directory(target))
      let filename = "video-puller-state-" <> day <> ".tar.gz.gpg"
      let partial = target <> "/." <> system.unique() <> ".gpg"
      system.protect(
        fn() {
          use _ <- result.try(
            crypt(installation, stage, [
              "--cipher-algo",
              "AES256",
              "--output",
              partial,
              "--symmetric",
              archive,
            ]),
          )
          use _ <- result.try(verify_in_stage(installation, partial, stage))
          use _ <- result.try(system.change_mode(partial, 384))
          let file = target <> "/" <> filename
          use _ <- result.try(
            simplifile.rename(partial, file)
            |> result.replace_error("Cannot publish encrypted backup"),
          )
          use digest <- result.try(system.sha256(file))
          Ok(
            json.object([
              #("path", json.string(file)),
              #("filename", json.string(filename)),
              #("sha256", json.string(digest)),
            ]),
          )
        },
        fn() {
          let _ = simplifile.delete(partial)
          Nil
        },
      )
    },
    fn() { cleanup_stage(stage) },
  )
}

fn collect(
  installation: Installation,
  snapshot: String,
) -> Result(Nil, String) {
  let data = checks.env(installation, "DATA_DIR", "")
  let source = checks.env(installation, "DB_PATH", "")
  let target = snapshot <> "/database.sqlite"
  let sql = ".backup '" <> string.replace(target, "'", "''") <> "'"
  use _ <- result.try(system.checked(
    "sqlite3",
    ["-bail", "-readonly", source, ".timeout 5000", sql],
    "",
    60_000,
  ))
  let paths = [
    #(data <> "/ytdl-sub/channels.txt", "channels.txt"),
    #(data <> "/ytdl-sub/desired-channels.txt", "desired-channels.txt"),
    #(data <> "/ytdl-sub/channel_ids.txt", "channel_ids.txt"),
    #(data <> "/ytdl-sub/download-history/archive.txt", "archive.txt"),
  ]
  use _ <- result.try(
    list.try_each(paths, fn(pair) {
      copy_optional(pair.0, snapshot <> "/" <> pair.1)
    }),
  )
  use _ <- result.try(copy_receipts(
    data <> "/ytdl-sub/playback-history",
    snapshot <> "/playback-history",
  ))
  use _ <- result.try(copy_recovery(
    data <> "/retired-library",
    snapshot <> "/recovery-state/retired",
  ))
  copy_recovery(
    data <> "/reconciliation-recovery",
    snapshot <> "/recovery-state/watched",
  )
}

fn copy_optional(source: String, destination: String) -> Result(Nil, String) {
  case simplifile.is_symlink(source) {
    Error(simplifile.Enoent) -> Ok(Nil)
    Ok(False) if source != "" ->
      case simplifile.copy_file(source, destination) {
        Ok(_) | Error(simplifile.Enoent) -> Ok(Nil)
        Error(_) -> Error("Cannot copy backup state file")
      }
    _ -> Error("Unsafe backup state file")
  }
}

fn copy_receipts(source: String, target: String) -> Result(Nil, String) {
  use _ <- result.try(system.private_directory(target))
  use entries <- result.try(directory_entries(source))
  entries
  |> list.filter(fn(name) {
    string.length(name) == 11 && !string.starts_with(name, ".")
  })
  |> list.try_each(fn(name) {
    copy_optional(source <> "/" <> name, target <> "/" <> name)
  })
}

fn copy_recovery(source: String, target: String) -> Result(Nil, String) {
  use _ <- result.try(system.private_directory(target))
  use entries <- result.try(directory_entries(source))
  entries
  |> list.filter(fn(name) { !string.starts_with(name, ".") })
  |> list.try_each(fn(name) {
    let directory = source <> "/" <> name
    let marker = directory <> "/.video-puller-recovery"
    case
      simplifile.is_directory(directory),
      simplifile.is_symlink(directory),
      simplifile.is_file(marker)
    {
      Ok(True), Ok(False), Ok(True) -> {
        let destination = target <> "/" <> name
        use _ <- result.try(system.private_directory(destination))
        use _ <- result.try(copy_optional(
          marker,
          destination <> "/.video-puller-recovery",
        ))
        copy_optional(
          directory <> "/original-paths.txt",
          destination <> "/original-paths.txt",
        )
      }
      _, _, _ -> Ok(Nil)
    }
  })
}

fn directory_entries(path: String) -> Result(List(String), String) {
  case simplifile.is_symlink(path) {
    Ok(False) | Error(simplifile.Enoent) ->
      case simplifile.read_directory(path) {
        Ok(entries) -> Ok(entries)
        Error(simplifile.Enoent) -> Ok([])
        Error(_) -> Error("Cannot read backup state directory")
      }
    _ -> Error("Unsafe backup state directory")
  }
}

pub fn verify(
  installation: Installation,
  encrypted: String,
) -> Result(Nil, String) {
  use stage <- result.try(system.temp_directory("video-puller-restore-"))
  system.protect(fn() { verify_in_stage(installation, encrypted, stage) }, fn() {
    cleanup_stage(stage)
  })
}

fn verify_in_stage(
  installation: Installation,
  encrypted: String,
  stage: String,
) -> Result(Nil, String) {
  let archive = stage <> "/restore.tar.gz"
  use _ <- result.try(
    crypt(installation, stage, ["--output", archive, "--decrypt", encrypted]),
  )
  use listing <- result.try(system.checked("tar", ["-tzf", archive], "", 60_000))
  use _ <- result.try(case list.all(string.split(listing, "\n"), safe_member) {
    True -> Ok(Nil)
    False -> Error("Unsafe path in encrypted backup")
  })
  let restored = stage <> "/restored"
  use _ <- result.try(system.private_directory(restored))
  use _ <- result.try(system.checked(
    "tar",
    ["-xzf", archive, "-C", restored],
    "",
    60_000,
  ))
  use check <- result.try(system.checked(
    "sqlite3",
    [
      "-bail",
      "-readonly",
      "file:" <> restored <> "/database.sqlite?immutable=1",
      "PRAGMA quick_check; SELECT count(*) FROM sqlite_master WHERE name IN ('subscription_config','seen_videos');",
    ],
    "",
    30_000,
  ))
  case
    check == "ok\n2"
    && simplifile.is_file(restored <> "/desired-channels.txt") == Ok(True)
  {
    True -> Ok(Nil)
    False -> Error("Restored app state failed validation")
  }
}

fn safe_member(member: String) -> Bool {
  case string.split(member, "/") {
    [".", ""] -> True
    [".", name, ..rest] ->
      list.contains(names, name)
      && list.all(rest, fn(part) { part != ".." && part != "." })
    _ -> False
  }
}

fn crypt(
  installation: Installation,
  stage: String,
  arguments: List(String),
) -> Result(String, String) {
  let key = key_path(installation)
  use _ <- result.try(case system.file_mode(key), simplifile.is_symlink(key) {
    Ok(384), Ok(False) -> Ok(Nil)
    _, _ ->
      Error(
        "The private backup recovery key is missing or has unsafe permissions",
      )
  })
  let gpg_home = stage <> "/gnupg"
  use _ <- result.try(system.private_directory(gpg_home))
  system.checked(
    "gpg",
    list.append(
      [
        "--homedir", gpg_home, "--batch", "--yes", "--pinentry-mode", "loopback",
        "--no-symkey-cache", "--passphrase-file", key,
      ],
      arguments,
    ),
    "",
    120_000,
  )
}

fn cleanup_stage(stage: String) -> Nil {
  let _ =
    system.checked(
      "gpgconf",
      ["--homedir", stage <> "/gnupg", "--kill", "gpg-agent"],
      "",
      5000,
    )
  let _ = system.remove_tree(stage)
  Nil
}
