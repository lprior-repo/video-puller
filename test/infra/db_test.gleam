/// Database initialization tests.
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/int
import gleam/list
import gleeunit
import gleeunit/should
import infra/db
import simplifile
import sqlight

pub fn accented_directory_and_database_filename_roundtrip_test() {
  unicode_database_roundtrip("Québec")
}

pub fn cjk_directory_and_database_filename_roundtrip_test() {
  unicode_database_roundtrip("漢字")
}

fn unicode_database_roundtrip(label: String) {
  let directory = "/tmp/video_puller_db_utf8_" <> label
  let filename = "database " <> label <> ".sqlite"
  let path = directory <> "/" <> filename
  simplifile.create_directory_all(directory) |> should.be_ok()
  remove_database(path)
  let conn = db.init_db(path) |> should.be_ok()
  db.exec_raw(conn, "CREATE TABLE unicode_probe (value TEXT NOT NULL)")
  |> should.be_ok()
  sqlight.query(
    "INSERT INTO unicode_probe VALUES (?)",
    conn,
    [sqlight.text("Québec / 漢字 / ☃")],
    decode.string,
  )
  |> should.be_ok()
  db.close(conn) |> should.be_ok()

  // Check the actual filesystem name, then reopen the same database and prove
  // that the saved row survived. No transliteration or alternate path is used.
  simplifile.is_file(path) |> should.equal(Ok(True))
  simplifile.read_directory(directory)
  |> should.be_ok()
  |> list.all(fn(name) {
    list.contains([filename, filename <> "-wal", filename <> "-shm"], name)
  })
  |> should.be_true()
  let reopened = db.init_db(path) |> should.be_ok()
  sqlight.query(
    "SELECT value FROM unicode_probe",
    reopened,
    [],
    decode.at([0], decode.string),
  )
  |> should.equal(Ok(["Québec / 漢字 / ☃"]))
  db.close(reopened) |> should.be_ok()
  simplifile.delete(directory) |> should.be_ok()
}

pub fn native_sqlite_serialized_mode_handles_concurrent_actor_writes_test() {
  let path = "/tmp/test_db_concurrent_actors.db"
  remove_database(path)
  let conn = db.init_db(path) |> should.be_ok()
  sqlight.query(
    "SELECT sqlite_compileoption_used('THREADSAFE=1')",
    conn,
    [],
    decode.at([0], decode.int),
  )
  |> should.equal(Ok([1]))
  db.exec_raw(conn, "CREATE TABLE concurrent_probe (id INTEGER PRIMARY KEY)")
  |> should.be_ok()
  let done = process.new_subject()
  list.each(list.range(0, 5), fn(worker) {
    let _ =
      process.spawn_unlinked(fn() {
        let outcome =
          list.try_each(list.range(0, 19), fn(index) {
            db.exec_raw(
              conn,
              "INSERT INTO concurrent_probe VALUES ("
                <> int.to_string(worker * 20 + index)
                <> ")",
            )
          })
        process.send(done, outcome)
      })
  })
  list.each(list.range(0, 5), fn(_) {
    process.receive(done, 10_000) |> should.equal(Ok(Ok(Nil)))
  })
  sqlight.query(
    "SELECT COUNT(*) FROM concurrent_probe",
    conn,
    [],
    decode.at([0], decode.int),
  )
  |> should.equal(Ok([120]))
  db.close(conn) |> should.be_ok()
  remove_database(path)
}

pub fn main() {
  gleeunit.main()
}

pub fn init_sets_durable_wal_pragmas_test() {
  let path = "/tmp/test_db_durability.db"
  remove_database(path)
  let conn = db.init_db(path) |> should.be_ok()

  sqlight.query("PRAGMA journal_mode;", conn, [], decode.at([0], decode.string))
  |> should.equal(Ok(["wal"]))
  sqlight.query("PRAGMA synchronous;", conn, [], decode.at([0], decode.int))
  |> should.equal(Ok([2]))
  sqlight.query("PRAGMA busy_timeout;", conn, [], decode.at([0], decode.int))
  |> should.equal(Ok([5000]))
  sqlight.query("PRAGMA quick_check;", conn, [], decode.at([0], decode.string))
  |> should.equal(Ok(["ok"]))

  db.close(conn) |> should.be_ok()
  remove_database(path)
}

pub fn init_rejects_corrupt_database_test() {
  let path = "/tmp/test_db_corrupt.db"
  remove_database(path)
  simplifile.write(path, "this is not a SQLite database") |> should.be_ok()

  db.init_db(path) |> should.be_error()
  remove_database(path)
}

pub fn init_rejects_unopenable_database_path_test() {
  let path = "/dev/null/video-puller.sqlite"
  db.init_db(path) |> should.be_error()
}

fn remove_database(path: String) {
  let _ = simplifile.delete(path)
  let _ = simplifile.delete(path <> "-wal")
  let _ = simplifile.delete(path <> "-shm")
  Nil
}
