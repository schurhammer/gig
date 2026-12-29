import gig/compiler
import gleeunit

const compile_options =
  compiler.CompileOptions(
    compiler: "clang",
    gc: True,
    release: True,
    debug: False,
    c_only: False,
    headers: False,
  )

pub fn main() {
  // self-compile
  compiler.compile("src/gig", compile_options)

  // run the tests
  gleeunit.main()
}
