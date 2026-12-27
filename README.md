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
- References to other sheets, such as `Sheet2!A1`, are read but not supported yet.

## Structure

The build is an sbt cross-project, because Number runs only on the JVM:

| Module | Platform | Contents |
|--------|----------|----------|
| `shared` | JVM and Scala.js | `Column` and `CellRef` (cell names such as `AB12`), and the JSON messages in `Api` |
| `jvm` | JVM | `SpreadsheetServer` (ZIO HTTP), `Sheet` (cells and their values), `Elements`, `Spreadsheet` (text rendering) |
| `js` | Scala.js | the browser UI, written with Laminar |

The server holds one spreadsheet in memory:

- `GET /api/sheet` returns every non-empty cell.
- `PUT /api/cells/A1` with `{"input": "1/3"}` sets cell A1 (an empty input clears it) and returns every non-empty cell.

Rows and columns are numbered from 1, as in any spreadsheet: A is column 1, ZZ is column 702.

## Testing

```
sbt test
```

runs the JVM tests and the Scala.js tests (the `shared` tests run on both).

## Number version

Cell references need Number 1.15.3 ([rchillyard/Number#1037](https://github.com/rchillyard/Number/issues/1037)).
Until that is released, the build uses `1.15.3-external-SNAPSHOT`, a local build of Number's
`feature/1037-external-reference` branch. To make it, in a clone of that branch:

```
sbt 'set ThisBuild / version := "1.15.3-external-SNAPSHOT"' publishLocal
```

## Not yet

- Saving: the sheet lives in the server's memory.
- Other sheets, ranges such as `A1:A10`, and functions over them such as `SUM`.
