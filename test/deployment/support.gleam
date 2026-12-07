import gleam/erlang/process
import infra/platform
import simplifile
import tooling/system

pub fn with_directory(action: fn(String) -> Nil) -> Nil {
  case platform.is_windows() {
    True -> Nil
    False -> {
      let assert Ok(root) = system.temp_directory("vp-deployment-")
      system.protect(fn() { action(root) }, fn() {
        let _ = system.remove_tree(root)
        Nil
      })
    }
  }
}

pub fn write(path: String, contents: String) -> Nil {
  let assert Ok(_) = simplifile.create_directory_all(platform.dirname(path))
  let assert Ok(_) = simplifile.write(path, contents)
  Nil
}

pub fn read(path: String) -> String {
  let assert Ok(contents) = simplifile.read(path)
  contents
}

pub fn state(initial: a) -> process.Subject(a) {
  let subject = process.new_subject()
  process.send(subject, initial)
  subject
}

pub fn update(subject: process.Subject(a), f: fn(a) -> #(a, b)) -> b {
  let assert Ok(previous) = process.receive(subject, 0)
  let #(next, output) = f(previous)
  process.send(subject, next)
  output
}

pub fn value(subject: process.Subject(a)) -> a {
  update(subject, fn(value) { #(value, value) })
}
