import deployment/support
import deployment/youtube_session
import gleam/list
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system

fn cookie(domain: String) -> String {
  domain <> "\tTRUE\t/\tTRUE\t0\tSID\tfake-session-value\n"
}

pub fn exports_only_youtube_domains_with_private_permissions_test() {
  support.with_directory(fn(root) {
    let file = root <> "/auth/youtube.cookies.txt"
    let contents =
      [
        ".youtube.com",
        "music.youtube.com",
        ".google.com",
        "evilyoutube.com",
        "youtube.com.example.org",
        ".unrelated.example",
      ]
      |> list.map(cookie)
      |> string.concat
    youtube_session.save_export(file, contents) |> should.equal(Ok(2))
    let exported = support.read(file)
    string.contains(exported, ".youtube.com\t") |> should.be_true
    string.contains(exported, "music.youtube.com\t") |> should.be_true
    string.contains(exported, "google.com") |> should.be_false
    string.contains(exported, "example") |> should.be_false
    system.file_mode(file) |> should.equal(Ok(384))
    system.file_mode(root <> "/auth") |> should.equal(Ok(448))
  })
}

pub fn missing_youtube_session_preserves_existing_export_test() {
  support.with_directory(fn(root) {
    let file = root <> "/cookies.txt"
    support.write(file, "previous export")
    youtube_session.save_export(file, cookie("google.com")) |> should.be_error
    support.read(file) |> should.equal("previous export")
  })
}

pub fn custom_output_does_not_change_existing_directory_permissions_test() {
  support.with_directory(fn(root) {
    let assert Ok(_) = system.change_mode(root, 493)
    let file = root <> "/cookies.txt"
    youtube_session.save_export(file, cookie("youtube.com"))
    |> should.equal(Ok(1))
    system.file_mode(root) |> should.equal(Ok(493))
    system.file_mode(file) |> should.equal(Ok(384))
  })
}

pub fn failed_save_keeps_existing_file_and_removes_temporary_file_test() {
  support.with_directory(fn(root) {
    let file = root <> "/cookies.txt"
    support.write(file, "previous export")
    youtube_session.save_export_with(file, cookie("youtube.com"), fn(_, _) {
      Error("disk full")
    })
    |> should.be_error
    support.read(file) |> should.equal("previous export")
    simplifile.read_directory(root) |> should.equal(Ok(["cookies.txt"]))
  })
}

pub fn cli_errors_never_expose_sensitive_exception_test() {
  let #(code, message) = youtube_session.outcome(Error("fake-sensitive-value"))
  code |> should.equal(1)
  string.contains(message, "fake-sensitive-value") |> should.be_false
}

pub fn netscape_http_only_case_and_boundary_filter_test() {
  let contents =
    "# Netscape HTTP Cookie File\r\n#HttpOnly_"
    <> cookie(".YOUTUBE.COM")
    <> cookie("x.youtube.com")
    <> cookie("youtube.com.evil")
    <> "youtube.com\tbroken\n"
  let assert Ok(#(filtered, count)) = youtube_session.filter_cookies(contents)
  count |> should.equal(2)
  string.contains(filtered, "#HttpOnly_.YOUTUBE.COM") |> should.be_true
  string.contains(filtered, "evil") |> should.be_false
}

pub fn browser_export_uses_local_input_and_removes_raw_cookies_test() {
  list.each([0, 1], fn(exit_code) {
    support.with_directory(fn(root) {
      let destination = root <> "/cookies.txt"
      support.write(destination, "previous export")
      let temporary = support.state("")
      let result =
        youtube_session.export_with(destination, "chrome", fn(arguments) {
          let assert [
            "--ignore-config",
            "--quiet",
            "--no-warnings",
            "--skip-download",
            "--cookies-from-browser",
            "chrome",
            "--cookies",
            raw,
            "--load-info-json",
            input,
          ] = arguments
          support.read(input) |> should.equal("[]")
          system.file_mode(raw) |> should.equal(Ok(384))
          let directory = platform.dirname(raw)
          system.file_mode(directory) |> should.equal(Ok(448))
          support.update(temporary, fn(_) { #(directory, Nil) })
          support.write(raw, cookie("youtube.com") <> cookie("google.com"))
          Ok(system.CommandResult(exit_code, "discarded private diagnostic"))
        })
      case exit_code {
        0 -> {
          result |> should.equal(Ok(1))
          string.contains(support.read(destination), "google.com")
          |> should.be_false
        }
        _ -> {
          result |> should.be_error
          support.read(destination) |> should.equal("previous export")
        }
      }
      simplifile.is_directory(support.value(temporary))
      |> should.equal(Ok(False))
    })
  })
}

pub fn invalid_browser_or_missing_destination_never_reads_browser_test() {
  list.each([#("cookies.txt", ""), #("", "chrome")], fn(settings) {
    youtube_session.export_with(settings.0, settings.1, fn(_) {
      panic as "Unauthorized browser access"
    })
    |> should.be_error
  })
}
