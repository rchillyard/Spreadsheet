# Spreadsheet

[![Codacy Badge](https://app.codacy.com/project/badge/Grade/315f185115054f2ba18985d557650e2c)](https://app.codacy.com/gh/rchillyard/Spreadsheet/dashboard)
[![Codacy Coverage](https://app.codacy.com/project/badge/Coverage/315f185115054f2ba18985d557650e2c)](https://app.codacy.com/gh/rchillyard/Spreadsheet/dashboard)
[![CircleCI](https://dl.circleci.com/status-badge/img/gh/rchillyard/Spreadsheet/tree/main.svg?style=shield)](https://dl.circleci.com/status-badge/redirect/gh/rchillyard/Spreadsheet/tree/main)

A spreadsheet whose cells are evaluated exactly with [Number](https://github.com/rchillyard/Number):
type `1/3 + 1/6` and the cell shows `½`; type `pi/2` and it shows `½𝛑`. Formulas can refer to
other cells, and stay exact through them: with `1/3` in A1, `pi * A1` shows `⅓𝛑`.

## Running it

```
sbt spreadsheetJVM/run
```

Then open http://localhost:8080. Set `PORT` to listen somewhere else.

The sheet is kept in `sheet.csv` in the repository root. To use another file, name it:

```
sbt "spreadsheetJVM/run budget.csv"
```

(or set `SHEET_FILE`). The server reads the file when it starts and writes it after every change.

Click a cell, type into the formula bar, and press Enter (to move down) or Tab (to move right).
Escape abandons the edit.

## Formulas

Cells use Number's plain syntax: `1/3`, `2^10`, `pi/2`, `sqrt(2)`, `22/7`, `2 * (pi + 1)^2`.
A formula can refer to other cells by name, as in `A1 * 3` or `sqrt(A2 * 2)`.

- Every cell is evaluated again whenever the sheet is shown, so changing a cell updates every cell that
  refers to it.
- An empty cell counts as 0.
- A cell that refers to a cell with an error shows which one ("refers to A1, which can't be evaluated").
- A circular reference is reported on every cell on the loop ("circular reference: A1 → B1 → A1"),
  rather than evaluated forever.
- A reference can name its own sheet, as in `budget!A1`, which means the same as `A1`. References to
  other sheets, such as `Sheet2!A1`, are read but not supported yet.

## Files

A sheet is saved as CSV ([RFC 4180](https://www.rfc-editor.org/rfc/rfc4180)): row 1 is the first line,
column A the first field. The file holds what was typed into each cell (`A1 * 3`, not its value), so a
sheet reads back exactly as it was. Another spreadsheet program can open the file, but will see the
formulas as text, and a CSV file from elsewhere can be opened here.

The sheet takes its name from the file: `budget.csv` holds the sheet `budget`. A file whose name isn't a
valid sheet name (a letter or underscore, then letters, digits and underscores) holds `Sheet1`.

If the file can't be read, the server won't start, so it never overwrites a file it didn't understand.
Each save writes a temporary file and moves it into place, so a failed save leaves the old file whole.

## Structure

The build is an sbt cross-project, because Number runs only on the JVM:

| Module | Platform | Contents |
|--------|----------|----------|
| `shared` | JVM and Scala.js | `Column` and `CellRef` (cell names such as `AB12`), `Csv`, and the JSON messages in `Api` |
| `jvm` | JVM | `SpreadsheetServer` (ZIO HTTP), `Sheet` (cells and their values), `SheetFile` (CSV files), `Elements`, `Spreadsheet` (text rendering) |
| `js` | Scala.js | the browser UI, written with Laminar |

The server holds one spreadsheet:

- `GET /api/sheet` returns the sheet's name and every non-empty cell.
- `PUT /api/cells/A1` with `{"input": "1/3"}` sets cell A1 (an empty input clears it), saves the sheet,
  and returns it as `GET` does.

Rows and columns are numbered from 1, as in any spreadsheet: A is column 1, ZZ is column 702.

## Testing

```
sbt test
```

runs the JVM tests and the Scala.js tests (the `shared` tests run on both).

## Not yet

- Other sheets, ranges such as `A1:A10`, and functions over them such as `SUM`.
