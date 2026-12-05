# VSCode nph integration

Format [Nim](https://nim-lang.org) code using [`nph`](https://github.com/arnetheduck/nph).

Full-featured `Nim` support including formatting via `nph` is available from the [official Nim extension](https://marketplace.visualstudio.com/items?itemName=NimLang.nimlang) - if you're using it, `vscode-nph` is no longer needed.

## Features

Enables formatting of Nim code via `Format document` from the command palette as well as format-on-save if enabled in settings.

Selected code can be formatted with `Format Selection` (Shift+Alt+F), which only reformats the lines in the selection (expanded to whole top-level statements) and leaves the rest of the file untouched.

If the `nph` binary in your `$PATH` is an older release without `--line-ranges` support, `Format Selection` falls back to formatting the whole file and shows a one-time notice suggesting an update.

## Requirements

You need to have `nph` installed and available in your `$PATH`.

Binaries are available for download from the [release page](https://github.com/arnetheduck/nph/releases).

**Enjoy!**
