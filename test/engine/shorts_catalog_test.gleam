import engine/shorts_catalog.{Entry}
import gleam/string
import gleeunit/should
import simplifile
import tooling/system

pub fn preserves_playlist_positions_after_filtering_restricted_sources_test() {
  let output =
    "firstId0001|public|1\notherId0002|subscriber_only|2\nthirdId0003|NA|3"
  shorts_catalog.parse(output, True)
  |> should.equal(Ok([Entry("firstId0001", 1), Entry("thirdId0003", 3)]))
  shorts_catalog.parse("partially written catalog row", True) |> should.be_error
}

pub fn an_archived_id_cannot_hide_older_missing_shorts_or_expand_batch_size_test() {
  let root = "/tmp/test_shorts_catalog_" <> system.unique()
  simplifile.create_directory_all(root) |> should.be_ok
  let snapshot = root <> "/archive.txt"
  simplifile.write(snapshot, "youtube firstId0001\n") |> should.be_ok
  let entries = [
    Entry("firstId0001", 1),
    Entry("otherId0002", 2),
    Entry("thirdId0003", 3),
  ]
  let pending = shorts_catalog.missing(entries, snapshot) |> should.be_ok
  pending |> should.equal([Entry("otherId0002", 2), Entry("thirdId0003", 3)])
  let source = root <> "/subscription.yaml"
  simplifile.write(
    source,
    "__preset__:\n  ytdl_options:\n    break_on_existing: False\n",
  )
  |> should.be_ok
  let batch = shorts_catalog.write_batch(source, pending, 1) |> should.be_ok
  let contents = simplifile.read(batch) |> should.be_ok
  contents |> string.contains("playlist_items: \"2\"") |> should.be_true()
  contents |> string.contains("break_on_existing: False") |> should.be_true()
  system.remove_tree(root) |> should.be_ok
}
