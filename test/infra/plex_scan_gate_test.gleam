import gleam/erlang/charlist.{type Charlist}
import gleam/erlang/process
import gleam/list
import gleeunit/should
import infra/plex
import tooling/system

pub fn scan_gate_cooldown_boundary_test() {
  with_gate(RefreshGate, fn(base) {
    reserve(RefreshGate, base, "4", 1000) |> should.equal(Ok(True))
    reserve(RefreshGate, base, "4", 300_999) |> should.equal(Ok(False))
    reserve(RefreshGate, base, "4", 301_000) |> should.equal(Ok(True))
  })
}

pub fn scan_gate_scope_isolation_test() {
  with_gate(RefreshGate, fn(base) {
    reserve(RefreshGate, base, "4", 1000) |> should.equal(Ok(True))
    reserve(RefreshGate, base, "5", 1000) |> should.equal(Ok(True))
    reserve(RefreshGate, base <> "/other", "4", 1000)
    |> should.equal(Ok(True))
  })
}

pub fn scan_gate_reservation_is_atomic_test() {
  with_gate(RefreshGate, fn(base) {
    let results = process.new_subject()
    let workers =
      list.range(1, 24)
      |> list.map(fn(_) {
        process.spawn_unlinked(fn() {
          process.send(results, reserve(RefreshGate, base, "4", 5000))
        })
      })
    system.protect(
      fn() {
        let received =
          list.map(workers, fn(_) {
            let assert Ok(value) = process.receive(results, 5000)
            value
          })
        received
        |> list.filter(fn(value) { value == Ok(True) })
        |> list.length
        |> should.equal(1)
        received
        |> list.filter(fn(value) { value == Ok(False) })
        |> list.length
        |> should.equal(23)
      },
      fn() { list.each(workers, process.kill) },
    )
  })
}

pub fn library_parse_error_does_not_reset_refresh_gate_test() {
  with_gate(RefreshGate, fn(base) {
    reserve(RefreshGate, base, "4", 9000) |> should.equal(Ok(True))
    plex.parse_videos_xml("not XML") |> should.equal([])
    reserve(RefreshGate, base, "4", 39_000) |> should.equal(Ok(False))
    reserve(RefreshGate, base, "4", 309_000) |> should.equal(Ok(True))
  })
}

pub fn section_trash_gate_cooldown_boundary_test() {
  with_gate(TrashGate, fn(base) {
    reserve(TrashGate, base, "4", 1000) |> should.equal(Ok(True))
    reserve(TrashGate, base, "4", 300_999) |> should.equal(Ok(False))
    reserve(TrashGate, base, "4", 301_000) |> should.equal(Ok(True))
  })
}

pub fn section_trash_gate_isolation_test() {
  with_gate(TrashGate, fn(base) {
    reserve(TrashGate, base, "4", 1000) |> should.equal(Ok(True))
    reserve(TrashGate, base, "5", 1000) |> should.equal(Ok(True))
  })
}

type CacheModule {
  PlexFfi
}

type Gate {
  RefreshGate
  TrashGate
}

fn with_gate(kind: Gate, run: fn(String) -> Nil) -> Nil {
  let base = "http://plex-scan-gate-test-" <> system.unique()
  system.protect(fn() { run(base) }, fn() {
    list.each([base, base <> "/other"], fn(url) {
      list.each(["4", "5"], fn(section) {
        let _ =
          erase(#(
            PlexFfi,
            kind,
            charlist.from_string(url),
            charlist.from_string(section),
          ))
        Nil
      })
    })
  })
}

fn reserve(
  kind: Gate,
  base: String,
  section: String,
  time: Int,
) -> Result(Bool, String) {
  let base = charlist.from_string(base)
  let section = charlist.from_string(section)
  case kind {
    RefreshGate -> reserve_scan(base, section, time, 300_000)
    TrashGate -> reserve_trash(base, section, time, 300_000)
  }
}

@external(erlang, "plex_ffi", "reserve_scan_gate_at")
fn reserve_scan(
  base: Charlist,
  section: Charlist,
  time: Int,
  cooldown: Int,
) -> Result(Bool, String)

@external(erlang, "plex_ffi", "reserve_trash_gate_at")
fn reserve_trash(
  base: Charlist,
  section: Charlist,
  time: Int,
  cooldown: Int,
) -> Result(Bool, String)

@external(erlang, "persistent_term", "erase")
fn erase(key: #(CacheModule, Gate, Charlist, Charlist)) -> Bool
