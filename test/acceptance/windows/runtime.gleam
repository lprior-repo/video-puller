import acceptance/support/runner
import acceptance/windows/common as c
import acceptance/windows/native as n
import gleam/dynamic/decode
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None}
import gleam/result
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system

pub type Installation {
  Installation(
    probe: n.Probe,
    root: String,
    package: String,
    install: String,
    state: String,
    media: String,
    port: Int,
    url: String,
  )
}

pub fn main() -> Nil {
  runner.run([
    #(
      "snapshots become visible only after atomic publication",
      snapshot_publication,
    ),
    #(
      "real packaged install, tools, startup, snapshots, persistence and uninstall",
      fn() { with_installation(full_lifecycle) },
    ),
    #("private state cannot become a media directory", fn() {
      with_installation(reject_private_media)
    }),
  ])
}

pub fn with_installation(scenario: fn(Installation) -> Nil) -> Nil {
  let assert Ok(root) = system.temp_directory("VP acceptance Québec ")
  let probe = n.start_probe()
  let install = platform.join(root, "User Name/VideoPuller")
  let port = system.free_port()
  let ctx =
    Installation(
      probe,
      root,
      c.env("VIDEO_PULLER_WINDOWS_PACKAGE"),
      install,
      platform.join(install, "state"),
      platform.join(root, "Media Québec"),
      port,
      "http://127.0.0.1:" <> int.to_string(port),
    )
  system.protect(fn() { scenario(ctx) }, fn() {
    let script = platform.join(install, "VideoPuller.ps1")
    case c.exists(script) {
      True -> {
        let _ =
          system.attempt(fn() {
            let _ = c.ps(probe, script, ["-Command", "stop"], 45_000)
            Nil
          })
        Nil
      }
      False -> Nil
    }
    n.stop_probe(probe)
    let _ = system.remove_tree(root)
    Nil
  })
}

pub fn install(ctx: Installation) -> Nil {
  c.ps(
    ctx.probe,
    platform.join(ctx.package, "install.ps1"),
    [
      "-InstallRoot",
      ctx.install,
      "-MediaDirectory",
      ctx.media,
      "-Port",
      int.to_string(ctx.port),
      "-MinFreeGB",
      "1",
    ],
    180_000,
  )
  |> c.check_output
}

pub fn start(ctx: Installation) -> n.Child {
  let shell =
    platform.join(
      c.env("WINDIR"),
      "System32/WindowsPowerShell/v1.0/powershell.exe",
    )
  let child =
    n.start(
      ctx.probe,
      shell,
      [
        "-NoProfile",
        "-NonInteractive",
        "-ExecutionPolicy",
        "Bypass",
        "-File",
        platform.join(ctx.install, "VideoPuller.ps1"),
      ],
      ".",
      [],
    )
  n.close_input(ctx.probe, child)
  c.eventually("Packaged service did not become healthy", 60_000, fn() {
    let assert None = n.poll(ctx.probe, child)
      as string.inspect(n.output(ctx.probe, child))
    c.health(ctx.url)
  })
  let assert Ok(health) = c.get_json(ctx.url <> "/health")
  c.string_field(health, "database") |> should.equal("connected")
  c.bool_field(health, "auto_download_enabled") |> should.be_false()
  child
}

pub fn stop(ctx: Installation, child: n.Child) -> Nil {
  c.ps(
    ctx.probe,
    platform.join(ctx.install, "VideoPuller.ps1"),
    ["-Command", "stop"],
    45_000,
  )
  |> c.check_output
  let _ = n.wait(ctx.probe, child, 25_000)
  Nil
}

pub fn snapshot_databases(root: String) -> List(String) {
  c.names(root)
  |> list.filter(fn(name) {
    let pieces = string.split(name, "-")
    case pieces {
      [year, month, day] ->
        string.length(year) == 4
        && string.length(month) == 2
        && string.length(day) == 2
        && list.all([year, month, day], fn(value) {
          list.all(string.to_graphemes(value), fn(digit) {
            string.contains("0123456789", digit)
          })
        })
      _ -> False
    }
  })
  |> list.filter_map(fn(name) {
    let directory = platform.join(root, name)
    let database = platform.join(directory, "database.sqlite")
    case
      simplifile.read(platform.join(directory, ".state-backup-marker")),
      c.exists(database)
    {
      Ok("complete\n"), True -> Ok(database)
      _, _ -> Error(Nil)
    }
  })
  |> list.sort(string.compare)
}

pub fn backup_manifest(root: String) -> List(#(String, String)) {
  c.files(root)
  |> list.sort(string.compare)
  |> list.map(fn(path) {
    let assert Ok(hash) = system.sha256(path)
    #(string.drop_start(path, string.length(root)), hash)
  })
}

fn snapshot_publication() -> Nil {
  let assert Ok(root) = system.temp_directory("vp snapshot ")
  system.protect(
    fn() {
      let stage = platform.join(root, "2026-11-29.partial")
      c.directory(stage)
      c.write(platform.join(stage, "database.sqlite"), "snapshot fixture")
      let marker = platform.join(stage, ".state-backup-marker")
      c.write(marker, "staging\n")
      snapshot_databases(root) |> should.equal([])
      c.write(marker, "complete\n")
      snapshot_databases(root) |> should.equal([])
      let final = platform.join(root, "2026-11-29")
      let assert Ok(_) = simplifile.rename(stage, final)
      snapshot_databases(root)
      |> should.equal([platform.join(final, "database.sqlite")])
    },
    fn() {
      let _ = system.remove_tree(root)
      Nil
    },
  )
}

fn platform_call(
  ctx: Installation,
  executable: String,
  args: List(String),
) -> String {
  n.checked(ctx.probe, executable, args, 30_000)
}

fn full_lifecycle(ctx: Installation) -> Nil {
  install(ctx)
  let config_path = platform.join(ctx.state, "windows-config.json")
  let config = c.json_file(config_path)
  n.canonical_path(ctx.probe, c.string_field(config, "media_directory"))
  |> should.equal(n.canonical_path(ctx.probe, ctx.media))
  c.bool_field(config, "subscription_backfill") |> should.be_false()
  c.decode(config, decode.at(["jellyfin", "delete_watched"], decode.bool))
  |> should.be_false()
  let channels = platform.join(ctx.state, "ytdl-sub/channels.txt")
  c.read(channels)
  |> string.split("\n")
  |> list.filter(fn(line) {
    string.trim(line) != "" && !string.starts_with(line, "#")
  })
  |> should.equal([])
  let record = c.json_file(platform.join(ctx.install, "installation.json"))
  let release =
    platform.join(
      ctx.install,
      "releases/" <> c.string_field(record, "release_id"),
    )
  let executable =
    platform.join(release, "shipment/video_puller/priv/windows/vp-platform.exe")
  let assert Ok(free) =
    platform_call(ctx, executable, ["free-space", ctx.media])
    |> string.trim
    |> int.parse
  let assert True = free > 0
  platform_call(ctx, executable, ["volume-id", ctx.media])
  |> string.contains("Volume{")
  |> should.be_true()
  let ledger = platform.join(ctx.state, "ledger Québec/completed.txt")
  let _ = platform_call(ctx, executable, ["prepare-ledger", ledger])
  c.write(ledger, "youtube local-smoke\n")
  let _ = platform_call(ctx, executable, ["sync-file", ledger])
  c.read(ledger) |> should.equal("youtube local-smoke\n")
  let stage = platform.join(ctx.install, "publish stage Québec")
  let published = platform.join(ctx.install, "publish final Québec")
  c.directory(stage)
  c.write(platform.join(stage, "archive.txt"), "snapshot contents")
  let _ =
    platform_call(ctx, executable, [
      "sync-file",
      platform.join(stage, "archive.txt"),
    ])
  let _ =
    platform_call(ctx, executable, ["publish-directory", stage, published])
  c.read(platform.join(published, "archive.txt"))
  |> should.equal("snapshot contents")
  simplifile.is_directory(stage) |> result.unwrap(False) |> should.be_false()
  c.directory(stage)
  let duplicate =
    n.run(
      ctx.probe,
      executable,
      ["publish-directory", stage, published],
      ".",
      [],
      10_000,
    )
  let assert True = duplicate.code != 0
  simplifile.is_directory(stage) |> should.equal(Ok(True))
  list.each(
    [
      #("ytdl-sub.exe", "--help"),
      #("yt-dlp.exe", "--version"),
      #("ffmpeg.exe", "-version"),
      #("ffprobe.exe", "-version"),
      #("deno.exe", "--version"),
    ],
    fn(tool) {
      n.run(
        ctx.probe,
        platform.join(release, "tools/" <> tool.0),
        [tool.1],
        ctx.state,
        [],
        30_000,
      )
      |> c.check_output
    },
  )
  let clip_dir = platform.join(ctx.media, "library/Smoke Channel/Season 2026")
  c.directory(clip_dir)
  let stem = platform.join(clip_dir, "s2026.e112801 - Local Clip")
  let clip = stem <> ".mp4"
  n.run(
    ctx.probe,
    platform.join(release, "tools/ffmpeg.exe"),
    [
      "-nostdin",
      "-hide_banner",
      "-loglevel",
      "error",
      "-f",
      "lavfi",
      "-i",
      "color=c=black:s=160x90:r=1",
      "-t",
      "1",
      "-c:v",
      "libx264",
      "-pix_fmt",
      "yuv420p",
      "-an",
      clip,
    ],
    ".",
    [],
    30_000,
  )
  |> c.check_output
  c.write(
    stem <> ".info.json",
    json.to_string(
      json.object([
        #("id", json.string("vp-windows-local-smoke")),
        #("channel_id", json.string("UC_LOCAL_TEST")),
        #("channel", json.string("Smoke Channel")),
        #("title", json.string("Local Clip")),
      ]),
    ),
  )
  let child = start(ctx)
  let backup_root = platform.join(ctx.install, "backups")
  c.eventually("The native state snapshot was not published", 20_000, fn() {
    snapshot_databases(backup_root) != []
  })
  list.each(snapshot_databases(backup_root), fn(snapshot) {
    c.check_database(snapshot)
    let assert True =
      c.query_int(snapshot, "SELECT count(*) FROM schema_migrations") > 0
  })
  let duplicate =
    c.ps(ctx.probe, platform.join(ctx.install, "VideoPuller.ps1"), [], 20_000)
  let assert True = duplicate.code != 0
  let upgrade =
    c.ps(
      ctx.probe,
      platform.join(ctx.package, "install.ps1"),
      ["-InstallRoot", ctx.install],
      120_000,
    )
  let assert True = upgrade.code != 0
  let shell =
    platform.join(
      c.env("WINDIR"),
      "System32/WindowsPowerShell/v1.0/powershell.exe",
    )
  let addresses =
    n.checked(
      ctx.probe,
      shell,
      [
        "-NoProfile",
        "-Command",
        "Get-NetTCPConnection -State Listen -LocalPort "
          <> int.to_string(ctx.port)
          <> " | Select-Object -ExpandProperty LocalAddress",
      ],
      30_000,
    )
  addresses
  |> string.trim
  |> string.split("\n")
  |> list.map(string.trim)
  |> list.unique
  |> should.equal(["127.0.0.1"])
  c.settings(ctx.url, [
    #("poll_interval_minutes", "73"),
    #("workers", "1"),
    #("days", "14"),
    #("skip_restricted", "1"),
  ])
  stop(ctx, child)
  let database = platform.join(ctx.state, "video_eater.db")
  c.check_database(database)
  c.query_int(
    database,
    "SELECT poll_interval_minutes FROM subscription_config WHERE id=1",
  )
  |> should.equal(73)
  let migrations =
    c.query_int(database, "SELECT count(*) FROM schema_migrations")
  let assert True = migrations > 0
  let restarted = start(ctx)
  stop(ctx, restarted)
  c.query_int(
    database,
    "SELECT poll_interval_minutes FROM subscription_config WHERE id=1",
  )
  |> should.equal(73)
  c.query_int(database, "SELECT count(*) FROM schema_migrations")
  |> should.equal(migrations)
  c.exists(clip) |> should.be_true()
  let assert True = snapshot_databases(backup_root) != []
  let manifest = backup_manifest(backup_root)
  c.ps(
    ctx.probe,
    platform.join(ctx.package, "uninstall.ps1"),
    ["-InstallRoot", ctx.install],
    120_000,
  )
  |> c.check_output
  list.each([database, config_path, channels, clip], fn(path) {
    c.exists(path) |> should.be_true()
  })
  backup_manifest(backup_root) |> should.equal(manifest)
  simplifile.is_directory(platform.join(ctx.install, "releases"))
  |> result.unwrap(False)
  |> should.be_false()
  c.ps(
    ctx.probe,
    platform.join(ctx.package, "install.ps1"),
    ["-InstallRoot", ctx.install],
    180_000,
  )
  |> c.check_output
  c.string_field(c.json_file(config_path), "secret_key")
  |> should.equal(c.string_field(config, "secret_key"))
  let reinstalled = start(ctx)
  stop(ctx, reinstalled)
}

fn reject_private_media(ctx: Installation) -> Nil {
  let output =
    c.ps(
      ctx.probe,
      platform.join(ctx.package, "install.ps1"),
      [
        "-InstallRoot",
        ctx.install,
        "-MediaDirectory",
        platform.join(ctx.state, "library"),
      ],
      120_000,
    )
  let assert True = output.code != 0
  c.exists(platform.join(ctx.install, "installation.json")) |> should.be_false()
}
