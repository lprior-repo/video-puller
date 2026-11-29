import acceptance/support/runner
import gleam/dict
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system
import tooling/windows_release

type Artifact {
  Artifact(version: String, url: String, sha256: String)
}

fn lock(path: String) {
  let decoder = {
    use schema <- decode.field("schema_version", decode.int)
    use artifacts <- decode.field(
      "artifacts",
      decode.dict(decode.string, {
        use version <- decode.field("version", decode.string)
        use url <- decode.field("url", decode.string)
        use sha256 <- decode.field("sha256", decode.string)
        decode.success(Artifact(version, url, sha256))
      }),
    )
    decode.success(#(schema, artifacts))
  }
  let contents = simplifile.read("deploy/windows/" <> path) |> should.be_ok
  let #(schema, artifacts) = json.parse(contents, decoder) |> should.be_ok
  schema |> should.equal(1)
  artifacts
}

pub fn runtime_pins() {
  let artifacts = lock("dependencies.lock.json")
  dict.keys(artifacts)
  |> list.sort(string.compare)
  |> should.equal(["deno", "erlang", "ffmpeg", "yt_dlp", "ytdl_sub"])
  list.each(dict.values(artifacts), fn(artifact) {
    windows_release.valid_hash(artifact.sha256, 64) |> should.be_true
    string.starts_with(artifact.url, "https://github.com/") |> should.be_true
    string.contains(artifact.url, "/releases/download/") |> should.be_true
    string.contains(artifact.url, "/latest/") |> should.be_false
    string.contains(artifact.url, "/nightly/") |> should.be_false
    {
      string.ends_with(artifact.url, ".zip")
      || string.ends_with(artifact.url, ".exe")
    }
    |> should.be_true
  })
  let erlang = dict.get(artifacts, "erlang") |> should.be_ok
  let tools = simplifile.read("mise.toml") |> should.be_ok
  string.contains(tools, "erlang = \"" <> erlang.version <> "\"")
  |> should.be_true
}

pub fn empty_channel_seed() {
  let seed = simplifile.read("deploy/windows/channels.txt") |> should.be_ok
  seed
  |> string.split("\n")
  |> list.each(fn(line) {
    let line = string.trim(line)
    { line == "" || string.starts_with(line, "#") } |> should.be_true
  })
}

pub fn official_setup_pins() {
  let artifacts = lock("setup-dependencies.lock.json")
  dict.keys(artifacts)
  |> list.sort(string.compare)
  |> should.equal(["inno_setup", "jellyfin"])
  list.each(dict.values(artifacts), fn(artifact) {
    windows_release.valid_hash(artifact.sha256, 64) |> should.be_true
    string.contains(artifact.url, "latest") |> should.be_false
    string.ends_with(artifact.url, ".exe") |> should.be_true
  })
  let compiler = dict.get(artifacts, "inno_setup") |> should.be_ok
  compiler.url
  |> should.equal(
    "https://github.com/jrsoftware/issrc/releases/download/is-"
    <> string.replace(compiler.version, ".", "_")
    <> "/innosetup-"
    <> compiler.version
    <> "-x64.exe",
  )
  let jellyfin = dict.get(artifacts, "jellyfin") |> should.be_ok
  jellyfin.url
  |> should.equal(
    "https://repo.jellyfin.org/files/server/windows/stable/v"
    <> jellyfin.version
    <> "/amd64/jellyfin_"
    <> jellyfin.version
    <> "_windows-x64.exe",
  )
}

fn powershell(source: String, environment: List(#(String, String))) {
  let response =
    system.run_with_env(
      "powershell.exe",
      ["-NoProfile", "-NonInteractive", "-Command", source],
      ".",
      environment,
      "",
      60_000,
    )
    |> should.be_ok
  response.exit_code |> should.equal(0)
}

pub fn powershell_parser() {
  powershell(
    "$failed = $false; Get-ChildItem -LiteralPath $env:VP_SCRIPT_DIR -Filter '*.ps1' | ForEach-Object { $tokens=$null; $errors=$null; [System.Management.Automation.Language.Parser]::ParseFile($_.FullName,[ref]$tokens,[ref]$errors) | Out-Null; foreach ($error in $errors) { Write-Output ($_.Name + ': ' + $error.ToString()); $failed=$true } }; if ($failed) { exit 1 }",
    [#("VP_SCRIPT_DIR", platform.absolute_path("deploy/windows"))],
  )
}

pub fn atomic_installation_record() {
  let directory = system.temp_directory("vp-json-replacement-") |> should.be_ok
  system.protect(
    fn() {
      let path = platform.join(directory, "record Québec.json")
      powershell(
        ". $env:VP_COMMON_SCRIPT; Write-VpJson $env:VP_JSON_TEST_PATH @{value='first'}; Write-VpJson $env:VP_JSON_TEST_PATH @{value='second'}",
        [
          #(
            "VP_COMMON_SCRIPT",
            platform.absolute_path("deploy/windows/common.ps1"),
          ),
          #("VP_JSON_TEST_PATH", path),
        ],
      )
      let contents = simplifile.read(path) |> should.be_ok
      json.parse(contents, decode.at(["value"], decode.string))
      |> should.equal(Ok("second"))
      simplifile.read_directory(directory)
      |> should.equal(Ok(["record Québec.json"]))
    },
    fn() {
      let _ = system.remove_tree(directory)
      Nil
    },
  )
}

pub fn main() {
  runner.run([
    #("Pinned runtime artifacts", runtime_pins),
    #("No seeded subscriptions", empty_channel_seed),
    #("Pinned official Setup dependencies", official_setup_pins),
    #("Native PowerShell parser", powershell_parser),
    #("Atomic installation record replacement", atomic_installation_record),
  ])
}
