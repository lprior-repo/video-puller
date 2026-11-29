import domain/core_types.{type DownloadResult, DownloadFailed, JobId}
import engine/downloader
import engine/ytdlp
import envoy
import gleam/erlang/process
import gleam/list
import gleam/result
import gleam/string
import gleeunit/should
import simplifile

/// Exercise the real actor and merged stdout/stderr capture with an offline
/// executable. Restore process-wide environment before asserting its result.
fn run_fixture(name: String, script: String) -> DownloadResult {
  let root = "/tmp/test_downloader_failure_" <> name
  let _ = simplifile.delete_all([root])
  simplifile.create_directory_all(root) |> should.be_ok()
  let executable = root <> "/yt-dlp"
  simplifile.write(executable, "#!/bin/sh\n" <> script) |> should.be_ok()
  simplifile.set_permissions_octal(executable, 0o700) |> should.be_ok()
  let previous =
    list.map(["PATH", "DATA_DIR"], fn(key) { #(key, envoy.get(key)) })
  let old_path = envoy.get("PATH") |> result.unwrap("/usr/bin:/bin")
  envoy.set("PATH", root <> ":" <> old_path)
  envoy.set("DATA_DIR", root <> "/state")
  let worker = downloader.start(ytdlp.default_config()) |> should.be_ok()
  let reply = process.new_subject()
  let progress = process.new_subject()
  process.send(
    worker,
    downloader.Download(
      JobId(name),
      "https://example.org/offline-fixture",
      reply,
      progress,
    ),
  )
  let outcome = process.receive(reply, 5000)
  process.send(worker, downloader.Shutdown)
  list.each(previous, fn(saved) {
    case saved.1 {
      Ok(value) -> envoy.set(saved.0, value)
      Error(_) -> envoy.unset(saved.0)
    }
  })
  let _ = simplifile.delete_all([root])
  outcome |> should.be_ok()
}

pub fn failure_reports_exit_code_and_stderr_without_progress_or_url_secrets_test() {
  let outcome =
    run_fixture(
      "stderr",
      "printf '%s\\n' 'Preparing download'\nprintf '\\033[31mERROR: HTTP Error 403: Forbidden at https://example.org/file?token=private-fixture\\033[0m\\n' >&2\nprintf '%s\\n' '[download] 25.0% of 100.0MiB' '[debug] private verbose log'\nexit 7\n",
    )
  outcome
  |> should.equal(DownloadFailed(
    JobId("stderr"),
    "Download failed with exit code 7: ERROR: HTTP Error 403: Forbidden at [URL]",
  ))
}

pub fn failure_uses_bounded_useful_output_when_no_error_prefix_is_present_test() {
  let detail = "Unavailable video: " <> string.repeat("é", 800)
  let outcome =
    run_fixture(
      "bounded",
      "printf '%s\\n' '"
        <> detail
        <> "' >&2\nprintf '%s\\n' 'Authorization: private-header'\nexit 1\n",
    )
  let assert DownloadFailed(_, message) = outcome
  message
  |> should.equal(
    "Download failed with exit code 1: " <> string.slice(detail, 0, 399) <> "…",
  )
  message |> string.contains("private-header") |> should.be_false()
}

pub fn silent_failure_reports_real_exit_code_without_inventing_a_reason_test() {
  run_fixture("silent", "exit 23\n")
  |> should.equal(DownloadFailed(
    JobId("silent"),
    "Download failed with exit code 23. No error details were reported.",
  ))
}
