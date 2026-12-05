#           nph
#        (c) Copyright 2023 Jacek Sieka
## Opinionated source code formatter

import
  std/[parseopt, strutils, os, sequtils, tables, terminal, options],
  ./hldiffpkg/edits,
  ./[
    astcmp, astyaml, phast, phastyaml, phmsgs, phlineinfos, phoptions, phparser,
    phrenderer,
  ],
  regex,
  toml_serialization,
  "$nim"/compiler/idents

static:
  doAssert NimMajor == 2 and NimMinor == 2, "nph needs a specific version of Nim"

type
  NphConfig = object
    exclude: seq[string]
    extendExclude {.serializedFieldName("extend-exclude").}: seq[string]
    includePatterns {.serializedFieldName("include").}: seq[string]
    color: Option[bool]

  CompiledPatterns = object
    excludePatterns: seq[Regex2]
    includePatterns: seq[Regex2]

const
  Version = gorge("git describe --long --dirty --always --tags")
  Usage =
    "nph - Nim formatter " & Version & """
Usage:
  nph [options] nimfiles...

Options:
  --check               check the formatting instead of performing it
  --diff                show diff of formatting changes without writing files
  --out:file            set the output file (default: overwrite the input file)
  --outDir:dir          set the output dir (default: overwrite the input files)
  --color               force colored diff output (only applies when --diff is given)
  --no-color            disable colored diff output
  --exclude:pattern     regex pattern for files/dirs to exclude (overrides defaults)
  --extend-exclude:pattern  regex pattern to add to default exclusions
  --include:pattern     regex pattern for files to include (default: \.nim(s|ble)?$)
  --line-ranges:range   only format the given line range(s), START-END, repeatable;
                          ranges expand to the smallest statements containing them
  --config:file         config file to use (default: .nph.toml if it exists)
  --version             show the version
  --help                show this help

Config file (.nph.toml):
  exclude = ["pattern1", "pattern2"]     # Override default exclusions
  extend-exclude = ["pattern3"]          # Add to default exclusions
  include = ["\.nim$", "\.nims$"]        # File patterns to include
  color = true                           # Enable colored diff output (default: auto)
"""
  DefaultExcludePatterns = [
    r"\.git", r"\.hg", r"\.svn", r"\.nimble", r"nimcache", r"nimbledeps", r"\.vscode",
    r"\.idea", r"__pycache__", r"node_modules", r"\.mypy_cache", r"\.pytest_cache",
    r"\.nox", r"\.tox", r"\.venv", r"venv", r"\.eggs", r"_build", r"buck-out", r"build",
    r"dist",
  ]
  DefaultIncludePattern = r"\.nim(s|ble)?$"
  ErrCheckFailed = 1
  ErrDiffChanges = 2 # --diff mode: changes found (but exit 0)
  ErrParseInputFailed = 3
  ErrParseOutputFailed = 4
  ErrEqFailed = 5
  ErrLineRangeFailed = 6

type
  LineRange = object
    start, stop: int # 1-based line numbers, inclusive

  LineSegment = object
    inStart, inEnd, outStart, outEnd: int
    selected: bool

  StmtUnit = object
    kind: TNodeKind
    line, endLine: int # 1-based line numbers, inclusive
    depth: int # nesting depth (0 = top-level)

proc writeHelp() =
  stdout.write(Usage)
  stdout.flushFile()
  quit(0)

proc writeVersion() =
  stdout.write(Version & "\n")
  stdout.flushFile()
  quit(0)

proc parse(input, filename: string, printTokens: bool, conf: ConfigRef): PNode =
  let fn = if filename == "-": "stdin" else: filename

  parseString(input, newIdentCache(), conf, fn, printTokens = printTokens)

func isNimFile(file: string): bool =
  ## Check if a file is a Nim file (i.e. ends in .nim/nims/nimble)
  let (_, _, ext) = file.splitFile()
  ext in [".nim", ".nims", ".nimble"]

proc makeConfigRef(): ConfigRef =
  let conf = newConfigRef()
  conf.errorMax = int.high
  conf

proc loadConfig(configFile: string): NphConfig =
  result =
    NphConfig(exclude: @[], extendExclude: @[], includePatterns: @[], color: none(bool))

  if not fileExists(configFile):
    return

  try:
    result = Toml.loadFile(configFile, NphConfig)
  except CatchableError as e:
    stderr.writeLine "Warning: Failed to parse config file: " & configFile & " (" & e.msg &
      ")"
    discard

func normalizePath(path: string): string =
  ## Normalize path to use forward slashes for cross-platform regex matching
  ## Following Black's approach: convert all backslashes to forward slashes
  path.replace("\\", "/")

proc compilePatterns(patterns: seq[string]): seq[Regex2] =
  result = newSeq[Regex2]()
  for pattern in patterns:
    try:
      result.add(re2(pattern))
    except RegexError as e:
      stderr.writeLine "Warning: Invalid regex pattern '" & pattern & "': " & e.msg

func shouldExclude(path: string, excludePatterns: seq[Regex2]): bool =
  let normalizedPath = normalizePath(path)
  excludePatterns.anyIt(normalizedPath.contains(it))

func shouldInclude(path: string, includePatterns: seq[Regex2]): bool =
  if includePatterns.len == 0:
    return true
  let normalizedPath = normalizePath(path)
  includePatterns.anyIt(normalizedPath.contains(it))

func matchesFilters(path: string, patterns: CompiledPatterns): bool =
  if shouldExclude(path, patterns.excludePatterns):
    return false
  if not shouldInclude(path, patterns.includePatterns):
    return false
  return true

proc printDiff(input, output, infile: string, color: bool) =
  ## Print unified diff between input and output
  let
    inputLines = input.split('\n')
    outputLines = output.split('\n')
    sm = sames(inputLines, outputLines)

  var begun = false
  for eds in grouped(sm, 3):
    if not begun:
      begun = true
      if color:
        stdout.styledWriteLine(styleBright, "--- " & infile)
        stdout.styledWriteLine(styleBright, "+++ " & infile & " (formatted)")
      else:
        stdout.writeLine("--- " & infile)
        stdout.writeLine("+++ " & infile & " (formatted)")

    let marker =
      "@@ -" & rangeUni(eds[0].s.a, eds[^1].s.b + 1) & " +" &
      rangeUni(eds[0].t.a, eds[^1].t.b + 1) & " @@"

    if color:
      stdout.styledWriteLine(fgCyan, marker)
    else:
      stdout.writeLine(marker)

    for ed in eds:
      case ed.ek
      of ekEql:
        for ln in inputLines[ed.s]:
          stdout.writeLine(" " & ln)
      of ekDel:
        for ln in inputLines[ed.s]:
          if color:
            stdout.styledWriteLine(fgRed, "-" & ln)
          else:
            stdout.writeLine("-" & ln)
      of ekIns:
        for ln in outputLines[ed.t]:
          if color:
            stdout.styledWriteLine(fgGreen, "+" & ln)
          else:
            stdout.writeLine("+" & ln)
      of ekSub:
        for ln in inputLines[ed.s]:
          if color:
            stdout.styledWriteLine(fgRed, "-" & ln)
          else:
            stdout.writeLine("-" & ln)
        for ln in outputLines[ed.t]:
          if color:
            stdout.styledWriteLine(fgGreen, "+" & ln)
          else:
            stdout.writeLine("+" & ln)

proc parseLineRange(s: string): LineRange =
  let parts =
    try:
      s.split('-').mapIt(it.parseInt())
    except ValueError:
      quit(
        "[Error] invalid line range '" & s & "', expected START-END", ErrLineRangeFailed
      )

  if parts.len != 2 or parts[0] < 1 or parts[1] < parts[0]:
    quit(
      "[Error] invalid line range '" & s & "', expected START-END", ErrLineRangeFailed
    )

  LineRange(start: parts[0], stop: parts[1])

proc topStmts(n: PNode): seq[PNode] =
  ## The top-level statements of a parsed file (the root is always nkStmtList)
  if n.kind == nkStmtList:
    n.sons
  else:
    @[n]

proc isLeaf(n: PNode): bool =
  ## Whether a node has no `sons` field (a literal/ident/comment leaf)
  n.kind in {
    nkCharLit .. nkUInt64Lit,
    nkFloatLit .. nkFloat128Lit,
    nkStrLit .. nkTripleStrLit,
    nkCommentStmt,
    nkIdent,
  }

proc collectUnits(n: PNode, depth: int, res: var seq[StmtUnit]) =
  ## Collect the statement units of a parsed file in document order. A
  ## statement unit is any child of an `nkStmtList` (at any nesting depth),
  ## which is the granularity at which code can be formatted independently.
  if n.kind in {nkStmtList, nkStmtListExpr, nkStmtListType}:
    for s in n.sons:
      if s.kind != nkEmpty:
        res.add(
          StmtUnit(
            kind: s.kind, line: s.info.line, endLine: s.endInfo.line, depth: depth
          )
        )
        collectUnits(s, depth + 1, res)
  elif not isLeaf(n):
    for s in n.sons:
      collectUnits(s, depth, res)

proc selectedRange(ranges: seq[LineRange], lineCount: int): seq[bool] =
  ## A 1-based (lineCount + 1) sized flag array marking the selected lines
  result = newSeq[bool](lineCount + 1)
  for r in ranges:
    let a = max(r.start, 1)
    let b = min(r.stop, lineCount)
    if a <= b:
      for i in a .. b:
        result[i] = true

proc splitForSplice(input: string): (seq[string], bool) =
  ## Split the input into lines, reporting whether it ended with a newline
  var lines = input.split('\n')
  let hadTrailingNewline = input.endsWith("\n")
  if hadTrailingNewline:
    lines.setLen(lines.len - 1)

  (lines, hadTrailingNewline)

proc spliceSegments(
    inputLines: openArray[string],
    outputLines: openArray[string],
    lineCount: int,
    segments: seq[LineSegment],
    hadTrailingNewline: bool,
): string =
  ## Splice the segments (in document order, non-overlapping) into the input
  var lines: seq[string]
  var i = 1
  for seg in segments:
    if seg.inStart > i:
      lines.add(inputLines[i - 1 .. seg.inStart - 2])

    lines.add(outputLines[seg.outStart - 1 .. seg.outEnd - 1])
    i = seg.inEnd + 1

  if i <= lineCount:
    lines.add(inputLines[i - 1 .. lineCount - 1])

  var r = lines.join("\n")
  if hadTrailingNewline:
    r.add "\n"

  r

proc spliceTopLevel(
    input, fullOutput: string, inNode, outNode: PNode, ranges: seq[LineRange]
): Option[string] =
  ## Splice the fully formatted output back into the input so that only the
  ## top-level statements intersecting the given line ranges are replaced by
  ## their formatted versions. Unselected statements and the lines between
  ## them are kept verbatim, which keeps the result valid Nim code.
  let
    (inputLines, hadTrailingNewline) = splitForSplice(input)
    lineCount = inputLines.len

  if lineCount == 0:
    return some(input)

  let selectedLines = selectedRange(ranges, lineCount)

  let
    inStmts = topStmts(inNode)
    outStmts = topStmts(outNode)

  if inStmts.len != outStmts.len:
    return none(string)

  # Build one segment per top-level statement, merging statements that share
  # a line (e.g. separated by `;`) so that a line is always spliced whole
  var segments: seq[LineSegment]
  for i in 0 ..< inStmts.len:
    let
      s = inStmts[i]
      inStart = s.info.line
      inEnd = s.endInfo.line

    if inStart < 1 or inEnd < inStart or inEnd > lineCount:
      return none(string)

    if segments.len > 0 and inStart <= segments[^1].inEnd:
      segments[^1].inEnd = max(segments[^1].inEnd, inEnd)
      segments[^1].outEnd = outStmts[i].endInfo.line
      segments[^1].selected =
        segments[^1].selected or
        selectedLines[segments[^1].inStart .. segments[^1].inEnd].anyIt(it)
    else:
      segments.add(
        LineSegment(
          inStart: inStart,
          inEnd: inEnd,
          outStart: outStmts[i].info.line,
          outEnd: outStmts[i].endInfo.line,
          selected: selectedLines[inStart .. inEnd].anyIt(it),
        )
      )

  let
    outputLines = fullOutput.split('\n')
    outLineCount = outputLines.len - 1 # fullOutput ends with a newline

  var lines: seq[string]

  # Lines between statements (e.g. blank lines) are taken from the formatted
  # output when any of them is selected - or when both surrounding statements
  # are selected - so that blank-line normalization is applied within the
  # requested ranges
  proc emitGap(inA, inB, outA, outB: int, forceFromOutput: bool) =
    if inA > inB:
      if forceFromOutput and outA <= outB:
        lines.add(outputLines[outA - 1 .. outB - 1])
    elif outA > outB:
      if not selectedLines[inA .. inB].anyIt(it):
        lines.add(inputLines[inA - 1 .. inB - 1])
    elif selectedLines[inA .. inB].anyIt(it) or forceFromOutput:
      lines.add(outputLines[outA - 1 .. outB - 1])
    else:
      lines.add(inputLines[inA - 1 .. inB - 1])

  emitGap(
    1, segments[0].inStart - 1, 1, outStmts[0].info.line - 1, segments[0].selected
  )
  for i, seg in segments:
    if seg.selected:
      lines.add(outputLines[seg.outStart - 1 .. seg.outEnd - 1])
    else:
      lines.add(inputLines[seg.inStart - 1 .. seg.inEnd - 1])

    if i + 1 < segments.len:
      let next = segments[i + 1]
      emitGap(
        seg.inEnd + 1,
        next.inStart - 1,
        seg.outEnd + 1,
        next.outStart - 1,
        seg.selected and next.selected,
      )
    else:
      emitGap(seg.inEnd + 1, lineCount, seg.outEnd + 1, outLineCount, seg.selected)

  var r = lines.join("\n")
  if hadTrailingNewline:
    r.add "\n"

  some(r)

proc spliceNested(
    input, fullOutput: string, inNode, outNode: PNode, ranges: seq[LineRange]
): Option[string] =
  ## Splice the fully formatted output back into the input at the finest
  ## granularity: only the statement units (at any nesting depth) that the
  ## requested ranges start in are replaced by their formatted versions, so
  ## that e.g. a function signature or a sibling block outside the range is
  ## left untouched. Returns none if the spliced result is not valid Nim
  ## (e.g. the input uses a non-canonical indentation), in which case the
  ## caller falls back to top-level splicing.
  let
    (inputLines, hadTrailingNewline) = splitForSplice(input)
    lineCount = inputLines.len

  if lineCount == 0:
    return some(input)

  let selectedLines = selectedRange(ranges, lineCount)

  var inUnits, outUnits: seq[StmtUnit]
  collectUnits(inNode, 0, inUnits)
  collectUnits(outNode, 0, outUnits)

  # The formatter preserves the statement structure, so the units must line
  # up one-to-one in document order; otherwise we can't map them safely
  if inUnits.len != outUnits.len:
    return none(string)

  for i in 0 ..< inUnits.len:
    if inUnits[i].kind != outUnits[i].kind or inUnits[i].line < 1 or
        inUnits[i].endLine < inUnits[i].line or inUnits[i].endLine > lineCount:
      return none(string)

  # Build the unit tree: the parent of a unit is the nearest preceding unit
  # at a shallower depth (the units are in pre-order)
  let n = inUnits.len
  var
    parent = newSeq[int](n)
    childCount = newSeq[int](n)
    stack: seq[int]

  for i, u in inUnits:
    while stack.len > 0 and inUnits[stack[^1]].depth >= u.depth:
      stack.setLen(stack.len - 1)

    parent[i] =
      if stack.len > 0:
        stack[^1]
      else:
        -1
    if parent[i] >= 0:
      childCount[parent[i]].inc

    stack.add(i)

  # A unit is spliced when the range starts in it (its first line is
  # selected) or it is a leaf the range reaches; otherwise the range is
  # further inside and we defer to its children. A spliced unit subsumes its
  # descendants, which are skipped.
  var spliced = newSeq[bool](n)
  for i in 0 ..< n:
    if parent[i] >= 0 and spliced[parent[i]]:
      continue

    if not selectedLines[inUnits[i].line .. inUnits[i].endLine].anyIt(it):
      continue

    if selectedLines[inUnits[i].line] or childCount[i] == 0:
      spliced[i] = true

  # Build one segment per spliced unit, merging units that share a line (e.g.
  # separated by `;`) so that a line is always spliced whole
  var segments: seq[LineSegment]
  for i in 0 ..< n:
    if spliced[i]:
      segments.add(
        LineSegment(
          inStart: inUnits[i].line,
          inEnd: inUnits[i].endLine,
          outStart: outUnits[i].line,
          outEnd: outUnits[i].endLine,
          selected: true,
        )
      )

  var merged: seq[LineSegment]
  for seg in segments:
    if merged.len > 0 and seg.inStart <= merged[^1].inEnd:
      merged[^1].inEnd = max(merged[^1].inEnd, seg.inEnd)
      merged[^1].outEnd = seg.outEnd
    else:
      merged.add(seg)

  if merged.len == 0:
    return some(input) # nothing in the ranges needs reformatting

  let outputLines = fullOutput.split('\n')
  let r = spliceSegments(inputLines, outputLines, lineCount, merged, hadTrailingNewline)

  # The spliced lines use the canonical indentation; if the input used a
  # different one the result is not valid Nim, so bail out and let the
  # caller fall back to top-level splicing. The parse is only a validity
  # check, so its (expected) errors are not printed
  let checkConf = makeConfigRef()
  checkConf.m.errorOutputs = {}
  discard parse(r, "spliced", false, checkConf)
  if checkConf.errorCounter > 0:
    return none(string)

  some(r)

proc spliceLineRanges(
    input, fullOutput: string, inNode: PNode, ranges: seq[LineRange]
): Option[string] =
  ## Splice the fully formatted output back into the input so that only the
  ## requested line ranges are reformatted. Tries the finest-grained (nested)
  ## splicing first and falls back to top-level statement splicing if the
  ## nested result is not valid Nim code.
  let outConf = makeConfigRef()
  let outNode = parse(fullOutput, "formatted", false, outConf)
  if outConf.errorCounter > 0:
    return none(string)

  let nested = spliceNested(input, fullOutput, inNode, outNode, ranges)
  if nested.isSome:
    return nested

  spliceTopLevel(input, fullOutput, inNode, outNode, ranges)

proc prettyPrint(
    infile, outfile: string,
    debug, check, diff, printTokens, color: bool,
    lineRanges: seq[LineRange] = @[],
): int =
  let
    conf = makeConfigRef()
    input =
      if infile == "-":
        readAll(stdin)
      else:
        readFile(infile)
    node = parse(input, infile, printTokens, conf)

  if conf.errorCounter > 0:
    localError(
      conf, TLineInfo(fileIndex: FileIndex(0)), "Skipped file, input cannot be parsed"
    )

    return ErrParseInputFailed

  var output = renderTree(node, conf)
  if not output.endsWith("\n"):
    output.add "\n"

  if conf.errorCounter > 0:
    return ErrParseOutputFailed

  # Only keep the formatted lines within the requested ranges (like Black's
  # --line-ranges): unselected top-level statements are preserved verbatim
  if lineRanges.len > 0:
    let spliced = spliceLineRanges(input, output, node, lineRanges)
    if spliced.isSome:
      output = spliced.get()
    else:
      stderr.writeLine(
        "Warning: could not splice line ranges, formatting the whole file"
      )

  # Handle --diff mode: print diff and exit early
  if diff:
    if input != output:
      printDiff(input, output, infile, color)
      # --diff alone is informational (exit 0), --diff --check fails (exit 1)
      return if check: ErrCheckFailed else: ErrDiffChanges
    else:
      return QuitSuccess # No changes needed

  if infile != "-":
    if debug:
      # Always write file in debug mode
      writeFile(infile & ".nph.yaml", treeToYaml(nil, node) & "\n")
      if infile != outfile:
        writeFile(outfile, output)
        writeFile(
          outfile & ".nph.yaml",
          treeToYaml(nil, parse(output, outfile, printTokens, newConfigRef())) & "\n",
        )
    elif fileExists(outfile) and output == readFile(outfile):
      # No formatting difference - don't touch file modificuation date
      return QuitSuccess

  let eq = equivalent(input, infile, output, if infile == "-": "stdout" else: outfile)

  template writeUnformatted() =
    if not debug and (infile != outfile or infile == "-"):
      # Write unformatted content
      if not check:
        if infile == "-":
          write(stdout, input)
        else:
          writeFile(outfile, input)

  case eq.kind
  of Same:
    if check:
      # Print which file would be reformatted (like Black)
      if input != output:
        stderr.writeLine("would reformat " & infile)
      ErrCheckFailed # We failed the equivalence check above
    else:
      # Formatting changed the file
      if not debug or infile == "-":
        if infile == "-":
          write(stdout, output)
        else:
          writeFile(outfile, output)

      QuitSuccess
  of ParseError:
    writeUnformatted()

    localError(
      conf,
      TLineInfo(fileIndex: FileIndex(0)),
      "Skipped file, formatted output cannot be parsed (bug! " & Version & ")",
    )

    ErrEqFailed
  of Different:
    writeUnformatted()

    stderr.writeLine "--- Input ---"
    stderr.writeLine input
    stderr.writeLine "--- Formatted ---"
    stderr.writeLine output
    stderr.writeLine "--- PRE ---"
    stderr.writeLine treeToYaml(nil, eq.a)
    stderr.writeLine "--- POST ---"
    stderr.writeLine treeToYaml(nil, eq.b)

    localError(
      conf,
      TLineInfo(fileIndex: FileIndex(0)),
      "Skipped file, formatted output does not match input (bug! " & Version & ")",
    )

    ErrEqFailed

proc main() =
  var
    outfile, outdir, configFile: string
    infiles = newSeq[string]()
    explicitFiles = newSeq[string]() # Files passed explicitly, not from dir walk
    explicitDirs = newSeq[string]() # Directories passed explicitly on the command line
    outfiles = newSeq[string]()
    debug = false
    check = false
    diff = false
    printTokens = false
    usesDir = false
    cliColorSet = false
    # Default to color if stdout is a TTY and NO_COLOR is not set or empty
    cliColor = getEnv("NO_COLOR") == "" and isatty(stdout)
    cliExclude = newSeq[string]()
    cliExtendExclude = newSeq[string]()
    cliInclude = newSeq[string]()
    cliLineRanges = newSeq[LineRange]()

  # Default config file location
  configFile = ".nph.toml"

  for kind, key, val in getopt():
    case kind
    of cmdArgument:
      if dirExists(key):
        usesDir = true
        explicitDirs.add(key)
      else:
        let f = key.addFileExt(".nim")
        infiles.add(f)
        explicitFiles.add(f) # Track explicitly passed files
    of cmdLongOption, cmdShortOption:
      case normalize(key)
      of "help", "h":
        writeHelp()
      of "version", "v":
        writeVersion()
      of "debug":
        debug = true
      of "print-tokens":
        printTokens = true
      of "check":
        check = true
      of "diff":
        diff = true
      of "output", "o", "out":
        outfile = val
      of "outDir", "outdir":
        outdir = val
      of "color":
        cliColorSet = true
        cliColor = true
      of "no-color", "nocolor":
        cliColorSet = true
        cliColor = false
      of "exclude":
        cliExclude.add(val)
      of "extend-exclude", "extendexclude":
        cliExtendExclude.add(val)
      of "include":
        cliInclude.add(val)
      of "line-ranges", "lineranges":
        cliLineRanges.add(parseLineRange(val))
      of "config":
        configFile = val
      of "":
        let f = "-"
        infiles.add(f)
        explicitFiles.add(f) # stdin is explicit
      else:
        writeHelp()
    of cmdEnd:
      assert(false) # cannot happen

  # Load config from file
  var config = loadConfig(configFile)

  # Determine final color setting with proper precedence:
  # 1. CLI flags (--color/--no-color) override everything
  # 2. TOML config file (color = true/false)
  # 3. Default behavior (TTY + NO_COLOR check)
  if not cliColorSet:
    if config.color.isSome:
      cliColor = config.color.get()
    # else: keep the default cliColor value (TTY + NO_COLOR check)

  # Validate --color requires --diff
  if cliColorSet and cliColor and not diff:
    quit "[Error] --color can only be used with --diff", 3

  # CLI options override config file
  # exclude and include completely replace config
  if cliExclude.len > 0:
    config.exclude = cliExclude
  if cliInclude.len > 0:
    config.includePatterns = cliInclude
  # extend-exclude adds to config patterns
  if cliExtendExclude.len > 0:
    config.extendExclude.add(cliExtendExclude)

  # Build final exclude patterns: defaults + extend-exclude, or just exclude if set
  var finalExcludePatterns: seq[string]
  if config.exclude.len > 0:
    # User specified exclude patterns - replace defaults
    finalExcludePatterns = config.exclude
  else:
    # Use defaults + any extend-exclude patterns
    finalExcludePatterns = @DefaultExcludePatterns
    finalExcludePatterns.add(config.extendExclude)

  # Build final include patterns
  var finalIncludePatterns: seq[string]
  if config.includePatterns.len > 0:
    finalIncludePatterns = config.includePatterns
  else:
    finalIncludePatterns = @[DefaultIncludePattern]

  # Pre-compile regex patterns for faster matching
  let compiledPatterns = CompiledPatterns(
    excludePatterns: compilePatterns(finalExcludePatterns),
    includePatterns: compilePatterns(finalIncludePatterns),
  )

  # Filter explicit files — they bypass exclusions (like Black)
  var filteredFiles = newSeq[string]()
  for file in infiles:
    if file in explicitFiles or matchesFilters(file, compiledPatterns):
      filteredFiles.add(file)
  infiles = filteredFiles

  # Walk explicitly passed directories, applying exclusions to relative paths
  # so that subdirs like "nimbledeps" are excluded but the dir itself is not.
  for dir in explicitDirs:
    for file in walkDirRec(dir):
      if not file.isNimFile:
        continue
      let n = normalizePath(file)
      let relPath = relativePath(n, normalizePath(dir))
      if matchesFilters(relPath, compiledPatterns):
        infiles.add(file)

  if infiles.len == 0:
    quit "[Error] no input file.", 3

  if outfile.len != 0 and outdir.len != 0:
    quit "[Error] out and outDir cannot both be specified", 3

  if outfile.len != 0 and usesDir:
    quit "[Error] out cannot be used alongside directories", 3

  if diff and (outfile.len != 0 or outdir.len != 0):
    quit "[Error] diff cannot be used with out or outDir", 3

  if outfile.len == 0 and outdir.len == 0:
    outfiles = infiles
  elif outfile.len != 0 and infiles.len > 1:
    # Take the last file to maintain backwards compatibility
    let infile = infiles[^1]

    infiles = @[infile]
    outfiles = @[outfile]
  elif outfile.len != 0:
    outfiles = @[outfile]
  elif outdir.len != 0:
    outfiles = infiles.mapIt($(joinPath(outdir, it)))

  var
    res = QuitSuccess
    filesReformatted = 0
    filesUnchanged = 0
    filesErrored = 0

  for (infile, outfile) in zip(infiles, outfiles):
    let (dir, _, _) = splitFile(outfile)

    createDir(dir)
    let err = prettyPrint(
      infile, outfile, debug, check, diff, printTokens, cliColor, cliLineRanges
    )

    # Track statistics for summary
    case err
    of QuitSuccess: filesUnchanged.inc
    of ErrCheckFailed, ErrDiffChanges: filesReformatted.inc
    else: filesErrored.inc

    # Keep going to show all diffs/errors instead of failing fast
    res = max(res, err)

  # Print summary for --check or --diff (like Black)
  if (check or diff) and infiles.len > 0:
    if filesReformatted > 0 or filesUnchanged > 0:
      var parts: seq[string]
      if filesReformatted > 0:
        let s = if filesReformatted == 1: "file" else: "files"
        parts.add $filesReformatted & " " & s & " would be reformatted"
      if filesUnchanged > 0:
        let s = if filesUnchanged == 1: "file" else: "files"
        parts.add $filesUnchanged & " " & s & " would be left unchanged"

      # Flush stdout to ensure diffs appear before summary when streams are merged
      stdout.flushFile()

      if check and filesReformatted > 0:
        stderr.writeLine "\nOh no! 💥 💔 💥"
      elif not check:
        stderr.writeLine "\nAll done! ✨ 👑 ✨"

      stderr.writeLine parts.join(", ") & "."

  # --diff alone exits 0 even with changes (informational)
  # --check or --diff --check exits 1 with changes (for CI)
  if res == ErrDiffChanges and not check:
    quit QuitSuccess
  else:
    quit res

when isMainModule:
  main()
