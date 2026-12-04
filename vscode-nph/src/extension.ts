// The module 'vscode' contains the VS Code extensibility API
// Import the module and reference it with the alias vscode in your code below
import * as child_process from "child_process";
import * as vscode from "vscode";

function rangeWholeFile(doc: vscode.TextDocument): vscode.Range {
  let lastlinum = doc.lineCount - 1;
  let first = doc.lineAt(0).range.start.character;
  let last = doc.lineAt(lastlinum).range.end.character;
  return new vscode.Range(0, first, lastlinum, last);
}

function getCwd(doc: vscode.TextDocument): string | undefined {
  return vscode.workspace.getWorkspaceFolder(doc.uri)?.uri.fsPath;
}

function getFormattedString(doc: vscode.TextDocument, range?: vscode.Range): string {
  let cmd = "nph -";
  if (range) {
    // nph --line-ranges uses 1-based inclusive line numbers
    cmd += ` --line-ranges:${range.start.line + 1}-${range.end.line + 1}`;
  }

  return child_process
    .execSync(cmd, {
      encoding: "utf-8",
      input: doc.getText(),
      cwd: getCwd(doc)
    })
    .toString();
}

// Whether the nph binary on PATH supports --line-ranges. Older releases don't,
// in which case we fall back to formatting the whole file. Probed once and
// cached; `nph --help` exits 0 and prints the option list.
let lineRangesSupported: boolean | null = null;
let warnedAboutOldNph = false;

function nphSupportsLineRanges(doc: vscode.TextDocument): boolean {
  if (lineRangesSupported !== null) {
    return lineRangesSupported;
  }

  try {
    const help = child_process.execSync("nph --help", {
      encoding: "utf-8",
      cwd: getCwd(doc)
    });
    lineRangesSupported = help.includes("--line-ranges");
  } catch {
    lineRangesSupported = false;
  }

  return lineRangesSupported;
}

// this method is called when your extension is activated
// your extension is activated the very first time the command is executed
export function activate(context: vscode.ExtensionContext) {
  let provider = {
    provideDocumentFormattingEdits(
      doc: vscode.TextDocument
    ): vscode.TextEdit[] {
      return [
        vscode.TextEdit.replace(rangeWholeFile(doc), getFormattedString(doc))
      ];
    },
    provideDocumentRangeFormattingEdits(
      doc: vscode.TextDocument,
      range: vscode.Range
    ): vscode.TextEdit[] {
      // nph only reformats the selected lines but reads the whole document,
      // so replace the entire file with the result
      if (nphSupportsLineRanges(doc)) {
        return [
          vscode.TextEdit.replace(rangeWholeFile(doc), getFormattedString(doc, range))
        ];
      }

      // Old nph without --line-ranges: format the whole file instead and let
      // the user know once
      if (!warnedAboutOldNph) {
        warnedAboutOldNph = true;
        vscode.window.showInformationMessage(
          "nph does not support --line-ranges, so the whole file was formatted. " +
            "Update nph to format only the selection."
        );
      }

      return [
        vscode.TextEdit.replace(rangeWholeFile(doc), getFormattedString(doc))
      ];
    }
  };
  context.subscriptions.push(vscode.languages.registerDocumentFormattingEditProvider(
    "nim", provider
  ));
  context.subscriptions.push(vscode.languages.registerDocumentRangeFormattingEditProvider(
    "nim", provider
  ));
  context.subscriptions.push(vscode.languages.registerDocumentFormattingEditProvider(
    "nims", provider
  ));
  context.subscriptions.push(vscode.languages.registerDocumentRangeFormattingEditProvider(
    "nims", provider
  ));
  context.subscriptions.push(vscode.languages.registerDocumentFormattingEditProvider(
    "nimble", provider
  ));
  context.subscriptions.push(vscode.languages.registerDocumentRangeFormattingEditProvider(
    "nimble", provider
  ));
}

// this method is called when your extension is deactivated
export function deactivate() { }