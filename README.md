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

Then open http://localhost:8080. Set `PORT` to listen somewhere else. The header shows the sheet's name,
and the versions of Spreadsheet and of Number that the server was built with.

The server logs each cell that can't be parsed or evaluated, as a warning: the cell's name, the exception's
class and message, and the formula. Only a root cause is logged: a cell that refers to a cell that can't be
evaluated is not. Every change evaluates the whole sheet again, so each error is logged only once, and again
only if its formula or its message changes.

The sheet is kept in `sheet.csv` in the repository root. To use another file, name it:

```
sbt "spreadsheetJVM/run budget.csv"
```

(or set `SHEET_FILE`). The server reads the file when it starts and writes it after every change.

Click a cell, type into the formula bar, and press Enter (to move down) or Tab (to move right).
Escape abandons the edit. Start an input with an apostrophe to make it text, as in other spreadsheets:
`'Total` shows `Total`.

The grid always has ten empty rows below the last cell in use, and two empty columns to its right,
so there is room to type; it grows as you fill it.

### The showcase

`examples/showcase.csv` shows off Number in a sheet, with examples drawn from its worksheets: fractions
that stay exact, roots, the golden ratio, π, e and i, measurements that carry their error, Newton's
method for √2, Fibonacci numbers tending to 𝛗, angles and percentages shown in units, sequences, and
quantities with units, such as the length of a pendulum computed from its period. Column C
shows each value as a decimal, so the exact and the decimal forms sit side by side.

```
sbt "spreadsheetJVM/run examples/showcase.csv"
```

The server saves every change back to the file, so work on a copy if you want to keep it as it is.

## Formats and column widths

Select some cells, then use the format bar below the formula bar:

- drag across cells, or click one and shift-click another, to select a block;
- click a column letter or a row number to select the whole column or row, and shift-click another
  to select several.

The format bar shows the settings of the cell you clicked first, and a change applies to the whole
selection:

| Setting | Choices |
|---------|---------|
| Show | **exactly**, as Number writes the value (`⅓`, `½𝛑`, `√2`), or **as decimals** (`0.<3>`, `1.571*`). A fraction is an exact decimal, its repeating digits in angle brackets, where that fits; otherwise it is approximate |
| Fractions | **Auto** (`1.5`, `22/7`), **Fraction** (`3/2`) or **Decimal** (`3.<142857>`) |
| ⅓ glyphs | whether a fraction with a glyph of its own is written with it: `⅓` or `1/3`. Number uses the glyph in every style, so turn this off to see `1/3` as `0.<3>` |
| 1,000s | whether the digits of a whole number, and of the whole part of a decimal, are grouped in threes with commas: `18,446,744,073,709,551,617`, `1,234.5`. A value that doesn't fit its column with commas is shown without. A sequence's terms are never grouped, because commas separate them |
| Font | the font the cells are drawn in: **sans-serif** (the default), **serif** or **monospace**. A number in a column with a width is always drawn monospaced, since the width is a number of characters of that font; its text is drawn in the font set |
| Bold, Italic | whether the cells are drawn in bold, or in italic |
| Unit | the unit values are shown in: **none**, **percent**, **radians**, **degrees**, or a currency, **dollars**, **pounds** or **euros**. See below |
| Show in | the units a quantity is shown in, typed as in a formula: `ft/s²`, `km`, `N`. It is converted to them from its own. Leave empty for its own. See [Quantities](#quantities) |
| Spill | how a cell that holds a sequence shows it: **none**, its first terms in the cell, or one term to a cell, **down** or **right**, for as many terms as the count beside it. See [Sequences](#sequences) |
| Width | for whole columns only: the column's width in characters. Values are fitted to it, and `######` shows that one doesn't fit, as in other spreadsheets. Leave it empty to let the column fit its contents |

**Clear formats** puts the selection back to the defaults.

Formats are applied in turn, as in other spreadsheets: each setting of a cell comes from the last
format applied to a range that includes it. Formatting a whole column or row also covers cells filled
in later. A decimal in a column with no width is shown to 20 characters.

To set a column's width with the mouse, drag the right edge of its letter; if whole columns are
selected, dragging the edge of one of them sets them all. Double-click the edge to let the column fit
its contents again. Text in a column with a width wraps, and its row grows to fit; numbers are never
wrapped, only shortened.

### Header rows and columns

The bars at the top (the formula bar, the format bar and the message line) stay in view however far the
grid is scrolled. So can the sheet's own headings: **Header rows** and **columns**, at the top right, say
how many of the first rows and columns stay put while the rest scrolls under them, as frozen panes do in
other spreadsheets. A heavier line marks where they end. Each can be 0 (the default) to 20; the showcase
has two header rows, its title and its column headings, and one header column, its labels. They are kept
with the formats.

### Units

A unit changes how a value is shown, not the value: a formula that refers to a cell shown in degrees
sees the same angle as before. These units are for pure numbers and angles: a value that has units of its
own, from its formula (see [Quantities](#quantities)), is always shown in those, and the cell's note says
so if another unit is set.

| Unit | Shows | Applies to |
|------|-------|------------|
| none | the value as Number gives it | anything |
| percent | hundredths, always as a decimal: ⅓ is `33.<3>%`, 0.0625 is `6.25%` | pure numbers: whole, rational or real |
| radians | the angle as a multiple of 𝛑: `½𝛑` | angles |
| degrees | the angle in degrees: ½𝛑 is `90°`, 𝛑/7 is `180/7°` | angles |
| dollars, pounds, euros | an amount of money, rounded to cents, with the symbol first: 1234.5 is `$1234.50`, or `$1,234.50` with 1,000s; ⅓ is `£0.33` | pure numbers: whole, rational or real |

A currency only changes how a value is shown, as the other units do: a cell showing `£0.33` still holds ⅓,
and a formula that refers to it gets ⅓. The Export as numbers writes the amount shown, 0.33.

With no unit set, a value is shown in its own: an angle in radians, anything else with none. The Unit
menu shows which. A value that a unit doesn't apply to, such as 2 in degrees or √2 as a percentage, is
shown in its own unit instead, in grey, and the reason is given when the cell is selected. So is a
value whose uncertainty is already written as a percentage (`9.81*` is ±0.005, written `±0.051%` once
multiplied by 100), which would otherwise end in two percent signs. The Unit menu always shows the unit
a cell is shown in, greyed when that isn't the one it was set to.

## Formulas

Cells use Number's plain syntax: `1/3`, `2^10`, `pi/2`, `sqrt(2)`, `22/7`, `2 * (pi + 1)^2`.
A formula can refer to other cells by name, as in `A1 * 3` or `sqrt(A2 * 2)`.

- Every cell is evaluated again whenever the sheet is shown, so changing a cell updates every cell that
  refers to it.
- An empty cell counts as 0. A text cell has no value, so a formula that refers to one can't be evaluated.
- A cell that refers to a cell with an error shows which one ("refers to A1, which can't be evaluated").
- A circular reference is reported on every cell on the loop ("circular reference: A1 → B1 → A1"),
  rather than evaluated forever.
- A reference can name its own sheet, as in `budget!A1`, which means the same as `A1`. References to
  other sheets, such as `Sheet2!A1`, are read but not supported yet.

### Quantities

A number in a formula can carry units (#1): `9.810(5) m/s²`, `16.50(5) s`, `3 kg`, `2 h + 30 min`. The
units follow the numeral, with or without a space, and the cell shows its value followed by its units.
A formula's units follow from its arithmetic, and a formula that refers to a cell takes that cell's units:
with g in B1 and a period in B2, `B1 * (B2 / (2 * pi))^2` shows `67.65(41) m`.

- A product, a quotient, a square root or an exact power combines units: (m/s²)·s² is m, 1 m · 1 m is m².
- A sum needs both sides in one dimension. It is in the left operand's unit, unless only the right
  operand's is one that both reach by an exact decimal factor: `2 m + 30 cm` is `2.3 m`, `30 cm + 2 m` is
  `230 cm`, and `1 in + 1 mm` is `26.4 mm`, since an inch is exactly 25.4 mm.
- Adding a length to a time (`1 m + 1 s`), an exponent with units, and a function such as `sin` of a value
  with units are errors, and the cell says why.
- Units belong to the numeral just before them, so `1/3 m` is 1 / (3 m), shown `⅓ 1/m`. Write a third of
  a metre as `1 m / 3`.
- A number with no units is a pure number, as before, and is shown as before.

To see a quantity in other units, type them in the format bar's **Show in**: g in m/s² shown in `ft/s²` is
`32.185(16) ft/s²`. Like Unit, this changes how the value is shown, not the value: a formula that refers to
the cell still sees m/s². The conversion is exact where the factor is, so 1 m in `ft` is `1250/381 ft`;
show it as decimals to see `3.280839895013123≈ ft`. Units that Number doesn't read, units that measure
something else (a length shown in `s`), and a pure number are shown as they are, and the reason is given
when the cell is selected.

Number reads and evaluates the units (`QuantityFormulaParser`, from Number 1.16.0; sequences from 1.16.1).

### Sequences

A cell can hold a whole sequence (#2), as Number's formula grammar reads it. It shows the first terms,
as many as fit in its column, and computes no more than it shows:

| Input | Shows |
|-------|-------|
| `primes` | 2, 3, 5, 7, 11, 13, 17, 19, … |
| `fibonacci` | 1, 1, 2, 3, 5, 8, 13, 21, … |
| `convergents(pi)` | 3, 22/7, 333/106, 355/113, … |
| `convergents(3/7)` | 0, ½, 3/7 |
| `take(primes, 5)` | 2, 3, 5, 7, 11 |

`convergents(x)` takes a rational x, whose continued fraction is finite, or one of the irrationals whose
continued fractions Number knows: `pi`, `e`, `𝛗`, `sqrt(2)`, `sqrt(3)` and `sqrt(19)`. Each term is shown
in the cell's format, so in a decimal column the convergents show their digits settling. To see more
terms than fit, hover over the cell: its tip lists every term the browser has, about 200 characters'
worth, such as the first 46 primes.

A formula can take terms from a sequence. Terms are counted from 1, so `term(fibonacci, n)` is F(n):

| Formula | Value |
|---------|-------|
| `term(primes, 10)` | 29, the tenth prime |
| `sum(fibonacci, 10)` | 143, the sum of the first ten terms |
| `convergent(pi, 4)` | 355/113, the same as `term(convergents(pi), 4)` |
| `bound(convergents(pi), 4)` | how far the fourth convergent can be from 𝛑 |
| `term(primes, 10) * 2 m` | 58 m: a term is a plain number, so it can carry units |

The sequence can be in another cell: if A1 holds `primes`, `term(A1, 25)` is 97 and `take(A1, 8)` is a
sequence of its own. A sequence has no single value, so arithmetic on it, such as `A1 + 1`, can't be
evaluated.

To give each term a cell of its own, set the cell's **Spill** to **down** or **right**, with a count:
the cell shows the first term, and the terms after it fall in the cells below it, or to its right.
Those cells show the terms in their own formats, and formulas can refer to them as to any other cell,
but nothing is typed or saved in them: the spill is a format of the cell that holds the sequence. A
spill stops short of a cell that isn't empty, and the cell that holds the sequence says so; typing into
a spilled cell stops the spill there. A finite sequence stops where its terms end.

A cell whose sequence spills holds its first term, as the cells below it hold the others, so a formula that
refers to it gets that term, not the sequence. A spill can't depend on a cell that it might spill into, so
a sequence that spills can't refer to an empty cell.

## Files

A sheet is saved as CSV ([RFC 4180](https://www.rfc-editor.org/rfc/rfc4180)): row 1 is the first line,
column A the first field. The file holds what was typed into each cell (`A1 * 3`, not its value), so a
sheet reads back exactly as it was. Another spreadsheet program can open the file, but will see the
formulas as text, and a CSV file from elsewhere can be opened here.

The sheet takes its name from the file: `budget.csv` holds the sheet `budget`. A file whose name isn't a
valid sheet name (a letter or underscore, then letters, digits and underscores) holds `Sheet1`.

CSV has no place for formats, so they are kept in a JSON file beside it: `budget.format.json` for
`budget.csv`. A sheet with no formats has no such file.

If either file can't be read, the server won't start, so it never overwrites a file it didn't understand.
Each save writes a temporary file and moves it into place, so a failed save leaves the old file whole.

### Exporting

The sheet's own file holds its formulas, which only this spreadsheet can evaluate. To send its values to
someone else, use the header's **Export CSV** links, which download a CSV file of the values:

- **as shown** (`showcase-shown.csv`): each cell as it is shown, in its format, but at full width, so no
  value is cut to `######`. Number's notation is kept: `⅓`, `½𝛑`, `9.810(5)`, `67.65(41) m`. This is the one to
  send to a colleague to read; another spreadsheet program will see these values as text.
- **as numbers** (`showcase-numbers.csv`): each number as a plain decimal, which another program reads as a
  number. It is the number the cell shows, in the unit or units it is shown in: ⅓ is `0.3333333333333333`,
  ½𝛑 shown in degrees is `90`, `9.810(5)` is `9.81`, and `67.65(41) m` is `67.6514577348514`. Exactness,
  uncertainty and units are lost. A whole number keeps all its digits.

In both, text is written without its apostrophe and a cell with an error is left empty. A value with no
plain decimal, such as `2i` or `∞`, and a sequence shown in its cell are written as they are shown, and the
terms of a spilled sequence as numbers. The files are UTF-8, with a byte order mark so that Excel reads `𝛑`,
`²` and `±` correctly.

## Structure

The build is an sbt cross-project, because Number runs only on the JVM:

| Module | Platform | Contents |
|--------|----------|----------|
| `shared` | JVM and Scala.js | `Column`, `CellRef` and `CellRange` (`AB12`, `A1:C5`, `B:D`, `3:5`), `Format` and `Formatting`, `Csv`, and the JSON messages in `Api` |
| `jvm` | JVM | `SpreadsheetServer` (ZIO HTTP), `Sheet` (cells and their values), `Measure` (a value and its units), `Display` (a value in its format and width), `Export` (values as CSV), `Sequences` (cells that hold sequences), `ErrorLog`, `SheetFile` (CSV and format files), `Elements`, `Spreadsheet` (text rendering) |
| `js` | Scala.js | the browser UI, written with Laminar |

The server holds one spreadsheet:

- `GET /api/sheet` returns the sheet's name, every non-empty cell (shown in its format, with the unit
  it is shown in, a `note` if it can't be shown in its format's unit, an `inNote` if it can't be shown in
  its format's `in` units, and, if it holds a sequence,
  its first `terms`, for the browser to fit to the cell), the cells sequences spill into (each with
  `spilledFrom`, the cell that holds the sequence), and the formats and column
  widths. Every response tells the browser not to keep it, so a rebuilt UI is seen on the next reload.
- `GET /api/export/shown` and `GET /api/export/numbers` download the values as CSV (see
  [Exporting](#exporting)).
- `PUT /api/cells/A1` with `{"input": "1/3"}` sets cell A1 (an empty input clears it).
- `POST /api/formats` with `{"range": "B:B", "format": {"decimal": true}}` applies a format to a range;
  the settings it leaves out are not changed. `format` may have `decimal` (true or false), `style`
  (`auto`, `fraction` or `decimal`), `vulgar` (true or false), `unit` (`"none"`, `"%"`, `"rad"` or
  `"°"`), `spill` (`"none"`, or a direction and a count: `"down 10"`, `"right 5"`) and `in` (the units a
  quantity is shown in, such as `"ft/s²"`, or `""` for its own).
- `DELETE /api/formats/A1:C5` clears the formats of a range.
- `PUT /api/columns/B/width` (or `/api/columns/B:D/width`) with `{"width": 12}` sets the width of
  columns; `{}` lets them fit their contents again.
- `PUT /api/headers` with `{"rows": 2, "columns": 1}` sets how many rows and columns stay in view as the
  grid scrolls.

Each request that changes the sheet saves it and returns it as `GET` does.

Rows and columns are numbered from 1, as in any spreadsheet: A is column 1, ZZ is column 702.

## Testing

```
sbt test
```

runs the JVM tests and the Scala.js tests (the `shared` tests run on both).

## Not yet

- Other sheets, ranges such as `A1:A10`, and functions over them such as `SUM`.
