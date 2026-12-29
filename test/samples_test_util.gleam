import gig/compiler
import gleam/list
import gleam/string
import shellout
import simplifile

fn file(name) {
  "samples/" <> name <> ".gleam"
}

const compile_options =
  compiler.CompileOptions(
    compiler: "clang",
    gc: True,
    release: True,
    debug: False,
    c_only: False,
    headers: False,
  )

pub fn compile_sample_erlang(name: String) {
  let file = file(name)
  let options = compiler.CompileOptions(..compile_options, c_only: True)
  compiler.compile(file, options)
  let c_file = string.replace(file, ".gleam", ".c")
  let assert Ok(erlang_compiled_c) = simplifile.read(c_file)
  erlang_compiled_c
}

pub fn compile_sample_native(name: String) {
  let file = file(name)
  let args = ["--gc", "--release", "-c", file]
  let assert Ok(_) = shellout.command("src/gig.exe", args, ".", [])
  let c_file = string.replace(file, ".gleam", ".c")
  let assert Ok(self_compiled_c) = simplifile.read(c_file)
  self_compiled_c
}

pub fn expect_equal_string(actual: String, expected: String) -> Nil {
  let diff =
    shellout.command(
      run: "bash",
      with: [
        "-c",
        "diff -u --color=always --label Actual --label Expected <(printf '%s' \"$A\") <(printf '%s' \"$B\")",
      ],
      in: ".",
      opt: [shellout.SetEnvironment([#("A", actual), #("B", expected)])],
    )

  case diff {
    Ok(_) -> Nil
    Error(#(_, diff)) -> panic as diff
  }
}

pub fn expected_output(name: String) {
  let file = file(name)
  let assert Ok(content) = simplifile.read(file)

  string.split(content, "\n")
  |> list.filter_map(fn(x) {
    case string.starts_with(x, "//// ") {
      True -> Ok(string.drop_start(x, 5))
      False -> Error(Nil)
    }
  })
  |> string.join("\n")
}

pub fn run_sample_erlang(name: String) {
  let file = file(name)
  let binary = compiler.compile(file, compile_options)
  let assert Ok(output) = shellout.command(binary, [], ".", [])
  string.trim(output)
}

pub fn run_sample_native(name: String) {
  let file = file(name)
  let assert Ok(_) =
    shellout.command("src/gig.exe", ["--gc", "--release", file], ".", [])

  let binary = string.replace(file, ".gleam", ".exe")
  let assert Ok(output) = shellout.command(binary, [], ".", [])
  string.trim(output)
}
