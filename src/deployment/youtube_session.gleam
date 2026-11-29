/// Explicitly authorized browser export. Only filtered YouTube cookies are published.
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import infra/platform
import simplifile
import tooling/system

pub fn youtube_domain(domain: String) -> Bool {
  let domain = domain |> string.lowercase |> remove_dot
  domain == "youtube.com" || string.ends_with(domain, ".youtube.com")
}

fn remove_dot(domain: String) -> String {
  case string.starts_with(domain, ".") {
    True -> remove_dot(string.drop_start(domain, 1))
    False -> domain
  }
}

pub fn filter_cookies(contents: String) -> Result(#(String, Int), String) {
  let lines = contents |> string.replace("\r\n", "\n") |> string.split("\n")
  let cookies =
    list.filter(lines, fn(line) {
      let data = case string.starts_with(line, "#HttpOnly_") {
        True -> string.drop_start(line, 10)
        False -> line
      }
      case string.split(data, "\t") {
        [domain, _, _, _, _, _, _] -> youtube_domain(domain)
        _ -> False
      }
    })
  case cookies {
    [] -> Error("No YouTube session cookies available")
    _ ->
      Ok(#(
        "# Netscape HTTP Cookie File\n" <> string.join(cookies, "\n") <> "\n",
        list.length(cookies),
      ))
  }
}

pub fn save_export(
  destination: String,
  contents: String,
) -> Result(Int, String) {
  save_export_with(destination, contents, system.atomic_write)
}

pub fn save_export_with(
  destination: String,
  contents: String,
  publish: fn(String, String) -> Result(Nil, String),
) -> Result(Int, String) {
  use filtered <- result.try(filter_cookies(contents))
  use _ <- result.try(system.private_directory(platform.dirname(destination)))
  use _ <- result.try(publish(destination, filtered.0))
  Ok(filtered.1)
}

pub fn export(destination: String, browser: String) -> Result(Int, String) {
  export_with(destination, browser, fn(arguments) {
    system.run("yt-dlp", arguments, "", "", 30_000)
  })
}

pub fn export_with(
  destination: String,
  browser: String,
  run: fn(List(String)) -> Result(system.CommandResult, String),
) -> Result(Int, String) {
  case
    list.contains(["chrome", "firefox", "safari"], browser) && destination != ""
  {
    False -> Error("Invalid explicitly authorized browser export settings")
    True -> {
      use temporary <- result.try(system.temp_directory("vp-session-"))
      system.protect(
        fn() {
          let raw = temporary <> "/cookies.txt"
          // An empty local input list avoids media extraction and website requests.
          let input = temporary <> "/empty-input.json"
          use _ <- result.try(system.atomic_write(input, "[]"))
          use _ <- result.try(system.atomic_write(
            raw,
            "# Netscape HTTP Cookie File\n",
          ))
          use output <- result.try(
            run([
              "--ignore-config",
              "--quiet",
              "--no-warnings",
              "--skip-download",
              "--cookies-from-browser",
              browser,
              "--cookies",
              raw,
              "--load-info-json",
              input,
            ]),
          )
          case output.exit_code {
            0 -> {
              use contents <- result.try(
                simplifile.read(raw)
                |> result.replace_error("Cannot read local browser export"),
              )
              save_export(destination, contents)
            }
            _ -> Error("Local browser export failed")
          }
        },
        fn() {
          let _ = system.remove_tree(temporary)
          Nil
        },
      )
    }
  }
}

pub fn outcome(value: Result(Int, String)) -> #(Int, String) {
  case value {
    Ok(count) -> #(
      0,
      json.to_string(
        json.object([
          #("saved", json.bool(True)),
          #("youtube_only", json.bool(True)),
          #("cookie_count", json.int(count)),
          #("mode", json.string("0600")),
        ]),
      ),
    )
    Error(_) -> #(
      1,
      json.to_string(
        json.object([
          #("saved", json.bool(False)),
          #(
            "message",
            json.string(
              "Browser cookie access unavailable; check the local browser and macOS permissions.",
            ),
          ),
        ]),
      ),
    )
  }
}
