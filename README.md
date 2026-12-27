# Spreadsheet

A spreadsheet whose cells are evaluated exactly with [Number](https://github.com/rchillyard/Number):
type `1/3 + 1/6` and the cell shows `½`; type `\pi/2` and it shows `½𝛑`.

## Running it

```
sbt spreadsheetJVM/run
```

Then open http://localhost:8080. Set `PORT` to listen somewhere else.

Click a cell, type into the formula bar, and press Enter (to move down) or Tab (to move right).
Escape abandons the edit. Cells use Number's expression syntax, the same as its `math` interpolator:
`1/3`, `2^10`, `\pi/2`, `\sqrt{2}`, `\frac{22}{7}`.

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

## Not yet

Cells can't refer to other cells yet: that needs a variable expression type in Number
([rchillyard/Number#1037](https://github.com/rchillyard/Number/issues/1037)).
