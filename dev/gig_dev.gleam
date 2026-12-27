import gleam/list
import gleam/string
import shellout
import simplifile

pub const samples_dir = "./samples/"

pub fn main() {
  let assert Ok(files) = simplifile.get_files(samples_dir)

  // remove old binaries so they don't interfere
  files
  |> list.filter(fn(file) { !string.ends_with(file, ".gleam") })
  |> list.map(fn(file) { simplifile.delete(file) })

  let code =
    [
      "pub fn ${case}_native_test() {",
      "  expect_equal_string(run_sample_native(\"${name}\"), expected_output(\"${name}\"))",
      "}",
      "",
      "pub fn ${case}_erlang_test() {",
      "  expect_equal_string(run_sample_erlang(\"${name}\"), expected_output(\"${name}\"))",
      "}",
      "",
      "pub fn ${case}_diff_test() {",
      "  expect_equal_string(compile_sample_native(\"${name}\"), compile_sample_erlang(\"${name}\"))",
      "}",
    ]
    |> string.join("\n")

  let samples =
    files
    |> list.map(string.replace(_, samples_dir, ""))
    |> list.filter(fn(file) { string.ends_with(file, ".gleam") })
    |> list.filter(fn(file) { !string.ends_with(file, ".patch.gleam") })
    |> list.map(string.replace(_, ".gleam", ""))
    |> list.sort(string.compare)
    |> list.map(generate(_, code))
    |> string.join("\n\n")

  let header =
    [
      "import samples_test_util.{",
      "  compile_sample_erlang,",
      "  compile_sample_native,",
      "  expect_equal_string,",
      "  expected_output,",
      "  run_sample_erlang,",
      "  run_sample_native,",
      "}",
      "",
    ]
    |> string.join("\n")

  let assert Ok(_) =
    simplifile.write("test/samples_test.gleam", string.append(header, samples))
  let assert Ok(_) =
    shellout.command("gleam", ["format", "test/samples_test.gleam"], ".", [])
}

fn generate(name: String, code: String) -> String {
  let code = string.replace(code, "${name}", name)
  string.replace(code, "${case}", string.replace(name, "/", "_"))
}
