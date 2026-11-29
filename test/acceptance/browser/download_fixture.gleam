/// Offline external command fixture. Application scheduling, downloads records,
/// progress handling and reconciliation are exercised by the real shipped app.
import envoy
import gleam/bit_array
import gleam/io
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/string
import gleam/uri
import infra/platform
import simplifile
import tooling/system

pub fn main() {
  let assert [executable, ..arguments] = system.arguments()
  let assert Ok(directory) = envoy.get("VP_UI_FIXTURE_DIR")
  case executable {
    "yt-dlp" -> ytdlp(arguments, directory)
    "ytdl-sub" -> subscriptions(directory)
    _ -> system.halt(9)
  }
}

fn ytdlp(arguments: List(String), directory: String) -> Nil {
  case
    list.contains(arguments, "--version"),
    option_value(arguments, "--output")
  {
    True, _ -> io.println("browser-acceptance-fixture")
    False, Ok(output) -> download(arguments, directory, output)
    False, Error(_) -> {
      let assert Ok(url) = list.last(arguments)
      let id =
        url
        |> bit_array.from_string
        |> hash_sha256
        |> bit_array.base16_encode
        |> string.uppercase
        |> string.slice(0, 22)
      io.println("UC" <> id)
      io.println("Acceptance channel")
    }
  }
}

fn download(
  arguments: List(String),
  directory: String,
  template: String,
) -> Nil {
  let assert Ok(url) = list.last(arguments)
  let assert Ok(address) = uri.parse(url)
  case address.host {
    Some("example.com") -> Nil
    _ -> system.halt(9)
  }
  let slug =
    address.path
    |> string.split("/")
    |> list.filter(fn(part) { part != "" })
    |> string.join("-")
  let assert Ok(_) =
    simplifile.write(
      platform.join(directory, slug <> ".args"),
      string.join(arguments, "\n") <> "\n",
    )
  let marker = platform.join(directory, slug <> ".attempted")
  case slug == "retry-once" && !is_file(marker) {
    True -> {
      let assert Ok(_) = simplifile.write(marker, "first attempt")
      io.println_error("Deliberate offline fixture failure for the Retry UI.")
      system.halt(1)
    }
    False -> Nil
  }
  io.println("[download] 25.0% of 100.0MiB at 1.0MiB/s ETA 00:10")
  system.sleep(case string.contains(slug, "slow") {
    True -> 10_000
    False -> 300
  })
  let output =
    template
    |> string.replace("%(channel)s", "Acceptance")
    |> string.replace("%(title)s", slug)
    |> string.replace("%(upload_date>%Y-%m-%d)s", "2026-11-29")
    |> string.replace("%(ext)s", "mp4")
  let assert Ok(_) = simplifile.create_directory_all(platform.dirname(output))
  let assert Ok(_) =
    simplifile.write(
      output,
      "Offline UI acceptance fixture; not downloaded media.",
    )
  io.println("[download] 100.0% of 100.0MiB at 1.0MiB/s ETA 00:00")
  io.println(output)
}

fn subscriptions(directory: String) -> Nil {
  io.println("Local browser acceptance fixture; no network access.")
  system.sleep(3000)
  case is_file(platform.join(directory, "fail-subscriptions")) {
    True -> {
      io.println_error(
        "ERROR: Offline acceptance fixture failure. The saved media must remain available.",
      )
      system.halt(1)
    }
    False -> io.println("No new videos to download.")
  }
}

fn option_value(arguments: List(String), flag: String) -> Result(String, Nil) {
  case arguments {
    [name, value, ..] if name == flag -> Ok(value)
    [_, ..rest] -> option_value(rest, flag)
    [] -> Error(Nil)
  }
}

fn is_file(path: String) -> Bool {
  simplifile.is_file(path) |> result.unwrap(False)
}

@external(erlang, "crypto", "hash")
fn hash(algorithm: Algorithm, bytes: BitArray) -> BitArray

type Algorithm {
  Sha256
}

fn hash_sha256(bytes: BitArray) -> BitArray {
  hash(Sha256, bytes)
}
