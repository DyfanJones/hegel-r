# Prints the Rust target that matches this build of R on Windows, as rextendr does.
arch <- R.version$arch
clang <- grepl("clang", Sys.getenv("R_COMPILED_BY"))
cat(
  if (arch == "aarch64") {
    "aarch64-pc-windows-gnullvm"
  } else if (clang) {
    "x86_64-pc-windows-gnullvm"
  } else {
    "x86_64-pc-windows-gnu"
  }
)
