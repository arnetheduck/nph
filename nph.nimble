# Package

version = "0.7.0"
author = "Jacek Sieka"
description = "Nim code formatter"
license = "MIT"
srcDir = "src"
bin = @["nph"]

# Dependencies

# TODO https://github.com/nim-lang/nimble/issues/1166
# Using exact version here and adding path manually :facepalm:
# run `nimble setup -l` to hopefully make it work
# Note that the parser used by the formatter and the parser used by the verifier
# might disagree if syntax changes are included in a Nim patch version.
# TODO: nph should learn how to check formatting with any nim version
requires "nim >= 2.2.0 & < 2.3", "compiler >= 2.2.0 & < 2.3"
requires "glob >= 0.11.3 & < 0.12.0"
requires "toml_serialization >= 0.2.18 & < 0.3.0"
requires "regex >= 0.26.3 & < 0.27.0"

proc build() =
  exec "nim c --debuginfo -o:nph src/nph"

task self, "Format nph itself":
  build()

  # Require there are no changes before self-formatting! Can stage if needed
  exec "git diff --no-ext-diff --quiet --exit-code"

  for file in listFiles("src"):
    if file.len > 4 and file[^4 ..^ 1] == ".nim":
      echo file
      exec "./nph " & file

import std/[algorithm, os, strformat]
task f, "Format":
  build()

  cd "tests/before"
  # Sort tests so that 00_empty always is first, which makes it a convenient
  # experimentation ground :)
  for file in sorted(listFiles(".")):
    if file.len > 4 and file[^4 ..^ 1] == ".nim":
      echo file
      exec &"""../../nph {quoteShell(file)} --outDir:../after --debug"""

task lr, "Test line range formatting":
  build()

  for f in sorted(listFiles("tests/line-ranges")):
    if f[^7 ..^ 1] == ".ranges":
      let name = f.splitFile.name
      var cmd = "./nph " & quoteShell("tests/line-ranges/" & name & ".nim")
      for r in readFile(f).splitLines():
        if r.len > 0:
          cmd &= " --line-ranges:" & r

      cmd &= " --out:" & quoteShell("tests/line-ranges/" & name & ".actual.nim")
      exec cmd

      let
        actual = readFile("tests/line-ranges/" & name & ".actual.nim")
        expected = readFile("tests/line-ranges/" & name & ".expected.nim")

      if actual != expected:
        echo "FAIL: " & name
        quit 1

  echo "line-ranges tests passed"

proc formatProject(name, url, branch: string, dirs: openArray[string], reset: bool) =
  if not dirExists("playground"):
    mkdir("playground")
  cd "playground/"
  if not dirExists(name):
    exec &"""git clone --single-branch --branch {branch} {url} {name}"""

  cd name

  if reset:
    exec &"git switch --discard-changes {branch}"
    exec "git restore --staged --worktree ."

  for dir in dirs:
    if dir.len > 0:
      cd dir
    exec "git ls-files | grep .nim$ | xargs nph"
    if dir.len > 0:
      cd ".."

  try:
    exec "git diff"
  except:
    discard

  cd "../.."

proc commitProject(name, url, branch: string, dirs: openArray[string]) =
  formatProject(name, url, branch, dirs, reset = true)

  cd "playground/" & name

  try:
    exec "git switch -C nph"
    exec "git commit -am \"Formatted with nph $(nph --version)\" --author \"nph <nph@example.com>\""
  except:
    discard

  cd "../.."

const projects = [
  ("Nim", "https://github.com/arnetheduck/Nim.git", "version-2-2", @["compiler", "lib"]),
  ("nim-results", "https://github.com/arnetheduck/nim-results.git", "master", @[""]),
  ("nimbus-eth2", "https://github.com/status-im/nimbus-eth2.git", "unstable", @[""]),
]

task play, "Format several popular projects":
  for p in projects:
    formatProject(p[0], p[1], p[2], p[3], reset = true)

task again, "Format code formatted by replay (instead of raw code)":
  for p in projects:
    formatProject(p[0], p[1], p[2], p[3], reset = false)

task replay, "Commit formatted sources":
  for p in projects:
    commitProject(p[0], p[1], p[2], p[3])
