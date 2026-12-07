import acceptance/windows/manifest
import gleam/list
import gleam/result
import gleam/string
import gleeunit/should
import simplifile
import tooling/system

pub fn repository_has_no_first_party_python_test() {
  system.checked(
    "git",
    [
      "ls-files",
      "--cached",
      "--others",
      "--exclude-standard",
      "--",
      "*.py",
      "*.pyw",
    ],
    ".",
    5000,
  )
  |> should.be_ok
  |> string.split("\n")
  |> list.filter(fn(path) { simplifile.is_file(path) |> result.unwrap(False) })
  |> should.equal([])
}

pub fn runtime_pins_test() {
  manifest.runtime_pins()
}

pub fn empty_channel_seed_test() {
  manifest.empty_channel_seed()
}

pub fn official_setup_pins_test() {
  manifest.official_setup_pins()
}
