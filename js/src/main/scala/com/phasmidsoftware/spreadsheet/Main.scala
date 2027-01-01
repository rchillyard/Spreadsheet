package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, CellView, FormatUpdate, SheetView, Terms, WidthUpdate}
import com.raquo.airstream.web.FetchOptions
import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.util.{Failure, Success, Try}

/**
  * The browser UI: a grid of cells, a formula bar, and a format bar.
  *
  * Click a cell to select it, type into the formula bar, then press Enter (move down) or Tab (move right)
  * to send the input to the server, which evaluates it with Number and returns the whole sheet.
  * Escape abandons the edit. An input that starts with an apostrophe, such as 'Total, is text.
  *
  * Drag across cells, or shift-click, to select a block; click a column letter or a row number to select
  * the whole column or row (shift-click to extend). The format bar applies to the selection: show values
  * exactly or as decimals, choose how fractions are written and the unit values are shown in, and, for
  * whole columns, fix their width.
  *
  * Drag the right edge of a column's letter to set its width, or double-click it to let the column fit its
  * contents again. Text in a column with a width wraps, and its row grows to fit.
  *
  * The bars stay at the top while the grid scrolls, and so do the sheet's header rows and columns, as many as
  * "Header rows" and "columns" say.
  */
object Main:
  private val minRows = 20
  private val minColumns = 8
  // The empty rows and columns drawn beyond the last cell in use, so that there is always room to type.
  private val spareRows = 10
  private val spareColumns = 2

  // The sheet as last returned by the server, keyed by cell name ("A1").
  private val cells: Var[Map[String, CellView]] = Var(Map.empty)
  private val formatting: Var[Formatting] = Var(Formatting.empty)
  // The cell the formula bar edits, and the corner a selection is extended from.
  private val anchor: Var[CellRef] = Var(CellRef("A1"))
  // The cells the format bar applies to; it always includes the anchor.
  private val selection: Var[CellRange] = Var(CellRange("A1"))
  // Whether the mouse is down on a cell, extending the selection as it moves.
  private val dragging: Var[Boolean] = Var(false)
  // The column edge being dragged, if one is, and the width shown for it while it is.
  private val resizing: Var[Option[Resize]] = Var(None)
  private val preview: Var[Option[(Column, Double)]] = Var(None)
  private val draft: Var[String] = Var("")
  // The sheet's name, as the server has it.
  private val sheetName: Var[String] = Var("")
  // A problem talking to the server, if there is one.
  private val problem: Var[Option[String]] = Var(None)
  // Requests to the server, each answered with the whole sheet.
  private val requests: EventBus[() => EventStream[Try[String]]] = EventBus()

  def main(args: Array[String]): Unit =
    renderOnDomContentLoaded(dom.document.getElementById("app"), app)

  private def app: HtmlElement =
    val formula = formulaInput
    // The page is the height of the window: the bars stay at the top, and the grid scrolls under them.
    div(
      cls("page"),
      FetchStream.get(url("sheet")).recoverToTry --> (received(_)),
      requests.events.flatMapSwitch(_()) --> (received(_)),
      documentEvents(_.onMouseUp) --> { _ =>
        dragging.set(false)
        resizing.now().foreach(endResize)
      },
      documentEvents(_.onMouseMove) --> { e =>
        resizing.now().foreach(r => preview.set(Some(r.column -> (r.from + e.clientX - r.x).max(characterWidth))))
      },
      headerTag(
        h1(
          "Number Spreadsheet",
          span(cls("sheet-name"), child.text <-- sheetName.signal),
          versionField("Spreadsheet", Versions.spreadsheet),
          versionField("Number", Versions.number),
          exportLinks,
          headersField
        ),
        div(cls("bar"), span(cls("ref"), child.text <-- anchor.signal.map(_.name)), formula),
        formatBar,
        messageLine
      ),
      div(cls("grid-wrap"), grid(formula))
    )

  // Links that download the sheet's values as CSV: as each cell shows them, or as plain numbers.
  private def exportLinks: HtmlElement =
    span(
      cls("export"),
      "Export CSV: ",
      a(href(url("export/shown")), title("Each cell as it is shown, in its format: to send to someone to read"), "as shown"),
      " · ",
      a(href(url("export/numbers")), title("Each number as a plain decimal, for another spreadsheet or program to calculate with"), "as numbers")
    )

  // How many of the first rows and columns stay in view while the rest of the grid scrolls: the sheet's headers.
  private def headersField: HtmlElement =
    val headers = formatting.signal.map(_.headers).distinct
    def count(what: String, get: SheetHeaders => Int, set: (SheetHeaders, Int) => SheetHeaders): HtmlElement =
      input(
        typ("number"), minAttr("0"), maxAttr(SheetHeaders.max.toString),
        title(s"How many of the first $what stay in view while the rest of the sheet scrolls: 0 for none."),
        value <-- headers.map(get(_).toString),
        inContext { field =>
          onChange.mapToValue --> { v =>
            val now = formatting.now().headers
            v.trim.toIntOption.filter(n => n >= 0 && n <= SheetHeaders.max) match {
              case Some(n) => if n != get(now) then setHeaders(set(now, n))
              // Not a count the sheet can have: put back the one it has.
              case None => field.ref.value = get(now).toString
            }
          }
        }
      )
    span(
      cls("headers"),
      "Header rows", count("rows", _.rows, (h, n) => h.copy(rows = n)),
      "columns", count("columns", _.columns, (h, n) => h.copy(columns = n))
    )

  // A read-only field showing a version, labelled with what it is the version of.
  private def versionField(what: String, version: String): HtmlElement =
    label(cls("version"), what, input(readOnly(true), tabIndex(-1), value(version), size(version.length)))

  private def formulaInput: Input =
    input(
      placeholder("A number or formula, e.g. 1/3, pi/2 or A1 * 2. Enter to save."),
      controlled(value <-- draft.signal, onInput.mapToValue --> draft.writer),
      onKeyDown --> { e =>
        e.key match {
          case "Enter" => e.preventDefault(); commit(below)
          case "Tab" => e.preventDefault(); commit(rightOf)
          case "Escape" => selectCell(anchor.now())
          case _ =>
        }
      }
    )

  /**
    * The format bar: the settings of the anchor cell, which apply to the whole selection when changed.
    */
  private def formatBar: HtmlElement =
    val current: Signal[Format] = formatting.signal.combineWith(anchor.signal).map((f, ref) => f.formatOf(ref).over(Format.default))
    // A decimal is written as Number's render(width, decimal = true) writes it, whatever the fraction
    // settings, so they are disabled while it is shown. They keep their values for when it isn't.
    val decimals: Signal[Boolean] = current.map(_.decimal.contains(true))
    val fractionTip = "How a fraction is written when values are shown exactly. Not used for decimals."
    val columns: Signal[Option[Seq[Column]]] = selection.signal.map(_.wholeColumns)
    // The unit the anchor cell is shown in, as the server says: with none set, an angle's is radians.
    // A cell with no value has only its format's.
    val unit: Signal[DisplayUnit] = cells.signal.combineWith(anchor.signal, current).map { (cs, ref, f) =>
      cs.get(ref.name).flatMap(_.unit).orElse(f.unit).getOrElse(DisplayUnit.Plain)
    }
    // Why the anchor cell isn't shown in its unit, if it isn't.
    val unitNote: Signal[Option[String]] = cells.signal.combineWith(anchor.signal).map((cs, ref) => cs.get(ref.name).flatMap(_.note))
    // Why the anchor cell isn't shown in the units its format's "in" gives, if it isn't.
    val inNote: Signal[Option[String]] = cells.signal.combineWith(anchor.signal).map((cs, ref) => cs.get(ref.name).flatMap(_.inNote))
    // How the anchor cell spills a sequence, and that now, for the spill controls' handlers.
    val spill: Signal[Spill] = current.map(_.spill.getOrElse(Spill.Summary))
    def currentSpill(): Spill = formatting.now().formatOf(anchor.now()).spill.getOrElse(Spill.Summary)
    val width: Signal[String] = formatting.signal.combineWith(columns).map { (f, cs) =>
      cs.flatMap(_.headOption).flatMap(f.widthOf).fold("")(_.toString)
    }
    div(
      cls("bar", "format"),
      span(cls("ref"), child.text <-- selection.signal.map(_.name)),
      label(
        "Show ",
        select(
          option(value("exact"), "exactly"),
          option(value("decimal"), "as decimals"),
          value <-- current.map(f => if f.decimal.contains(true) then "decimal" else "exact"),
          onChange.mapToValue --> (v => applyFormat(Format(decimal = Some(v == "decimal"))))
        )
      ),
      label(
        "Fractions ",
        cls("disabled") <-- decimals,
        title(fractionTip),
        select(
          disabled <-- decimals,
          FractionStyle.values.toSeq.map(s => option(value(s.toString.toLowerCase), s.toString)),
          value <-- current.map(_.style.getOrElse(FractionStyle.Auto).toString.toLowerCase),
          onChange.mapToValue --> (v => applyFormat(Format(style = FractionStyle.values.find(_.toString.equalsIgnoreCase(v)))))
        )
      ),
      label(
        cls("disabled") <-- decimals,
        title(fractionTip),
        input(
          typ("checkbox"),
          disabled <-- decimals,
          checked <-- current.map(_.vulgar.getOrElse(true)),
          onChange.mapToChecked --> (b => applyFormat(Format(vulgar = Some(b))))
        ),
        " ⅓ glyphs"
      ),
      label(
        title("Group the digits of whole numbers in threes with commas: 1,234,567 and $1,234.50."),
        input(
          typ("checkbox"),
          checked <-- current.map(_.commas.contains(true)),
          onChange.mapToChecked --> (b => applyFormat(Format(commas = Some(b))))
        ),
        " 1,000s"
      ),
      label(
        "Font ",
        title("The font the cells are drawn in. A number in a column with a width is always monospaced, to fit the width."),
        select(
          FontFamily.values.toSeq.map(f => option(value(f.toString.toLowerCase), fontName(f))),
          value <-- current.map(_.font.getOrElse(FontFamily.Sans).toString.toLowerCase),
          onChange.mapToValue --> (v => applyFormat(Format(font = FontFamily.values.find(_.toString.equalsIgnoreCase(v)))))
        )
      ),
      label(
        cls("bold"),
        input(
          typ("checkbox"),
          checked <-- current.map(_.bold.contains(true)),
          onChange.mapToChecked --> (b => applyFormat(Format(bold = Some(b))))
        ),
        " Bold"
      ),
      label(
        cls("italic"),
        input(
          typ("checkbox"),
          checked <-- current.map(_.italic.contains(true)),
          onChange.mapToChecked --> (b => applyFormat(Format(italic = Some(b))))
        ),
        " Italic"
      ),
      label(
        "Unit ",
        // Greyed, but still usable, when the selected cell's value can't be shown in its unit.
        cls("noted") <-- unitNote.map(_.isDefined),
        title <-- unitNote.map(_.getOrElse("The unit values are shown in. It changes how they look, not what they are.")),
        select(
          DisplayUnit.values.toSeq.map(u => option(value(u.toString.toLowerCase), unitName(u))),
          value <-- unit.map(_.toString.toLowerCase),
          onChange.mapToValue --> (v => applyFormat(Format(unit = DisplayUnit.values.find(_.toString.equalsIgnoreCase(v)))))
        )
      ),
      label(
        "Show in ",
        // Greyed, but still usable, when the selected cell's value can't be shown in these units.
        cls("noted") <-- inNote.map(_.isDefined),
        title <-- inNote.map(_.getOrElse("The units a quantity is shown in, such as ft/s² or km: it is converted to them. Leave empty for its own.")),
        input(
          typ("text"), cls("in"), placeholder("own units"),
          value <-- current.map(_.in.getOrElse("")),
          onChange.mapToValue --> (v => applyFormat(Format(in = Some(v.trim))))
        )
      ),
      label(
        "Spill ",
        title("How a sequence, such as primes, is shown: its first terms in its cell, or one term to a cell, down or to the right."),
        select(
          option(value("none"), "none"),
          option(value("down"), "down"),
          option(value("right"), "right"),
          value <-- spill.map(spillDirection),
          onChange.mapToValue --> { v =>
            val n = spillCount(currentSpill())
            applyFormat(Format(spill = Some(v match {
              case "down" => Spill.Down(n)
              case "right" => Spill.Right(n)
              case _ => Spill.Summary
            })))
          }
        ),
        input(
          typ("number"), minAttr("1"), maxAttr(Spill.maxCount.toString), cls("count"),
          title("How many terms the sequence spills: the cell that holds it shows the first."),
          disabled <-- spill.map(_.count.isEmpty),
          value <-- spill.map(s => s.count.fold("")(_.toString)),
          onChange.mapToValue --> { v =>
            v.trim.toIntOption.filter(n => n >= 1 && n <= Spill.maxCount).foreach { n =>
              currentSpill() match {
                case Spill.Down(_) => applyFormat(Format(spill = Some(Spill.Down(n))))
                case Spill.Right(_) => applyFormat(Format(spill = Some(Spill.Right(n))))
                case Spill.Summary => ()
              }
            }
          }
        )
      ),
      label(
        "Width ",
        input(
          typ("number"), minAttr("1"), maxAttr(Formatting.maxWidth.toString), cls("width"),
          placeholder("auto"),
          title("The column's width in characters: select whole columns (click a letter) to set it. Leave empty to fit."),
          disabled <-- columns.map(_.isEmpty),
          value <-- width,
          onChange.mapToValue --> (v => setWidth(v.trim.toIntOption))
        )
      ),
      button("Clear formats", onClick --> (_ => clearFormats()))
    )

  // Why a cell is shown otherwise than its format asks, if it is: its unit's note and its units' note, together.
  private def notes(v: CellView): Option[String] = Option((v.note ++ v.inNote).mkString("; ")).filter(_.nonEmpty)

  // How the format bar names a font family.
  private def fontName(f: FontFamily): String = f match {
    case FontFamily.Sans => "sans-serif"
    case FontFamily.Serif => "serif"
    case FontFamily.Mono => "monospace"
  }

  // How the format bar names a unit.
  private def unitName(u: DisplayUnit): String = u match {
    case DisplayUnit.Plain => "none"
    case DisplayUnit.Percent => "percent (%)"
    case DisplayUnit.Radians => "radians"
    case DisplayUnit.Degrees => "degrees (°)"
    case DisplayUnit.Dollars => "dollars ($)"
    case DisplayUnit.Pounds => "pounds (£)"
    case DisplayUnit.Euros => "euros (€)"
  }

  private def messageLine: HtmlElement =
    val message: Signal[Either[String, String]] =
      problem.signal.combineWith(anchor.signal, cells.signal).map { (p, ref, cs) =>
        p.map(Left(_))
          .orElse(cs.get(ref.name).flatMap(_.error).map(e => Left(s"${ref.name}: $e")))
          .orElse(cs.get(ref.name).flatMap(notes).map(n => Right(s"${ref.name}: $n")))
          .orElse(cs.get(ref.name).flatMap(_.spilledFrom).map(a => Right(s"${ref.name}: ${spilledTip(a)}")))
          .getOrElse(Right("Values stay exact where Number can keep them so: try 1/3 + 1/6, sqrt(2) or pi/2, and refer to other cells, as in A1 + B2."))
      }
    // A formula that doesn't parse, after its error, with the fault marked: the text before it, it, and after it.
    val fault: Signal[Option[(String, String, String)]] =
      problem.signal.combineWith(anchor.signal, cells.signal).map { (p, ref, cs) =>
        if p.isDefined then None else cs.get(ref.name).flatMap(faultIn)
      }
    div(
      cls("message"),
      cls("error") <-- message.map(_.isLeft),
      child.text <-- message.map(_.merge),
      children <-- fault.map(_.toList.map { (before, at, after) =>
        span(cls("formula"), before, span(cls("fault"), if at.isEmpty then " " else at), after)
      })
    )

  // The formula in a cell that doesn't parse, split around its fault, if it has one.
  private def faultIn(v: CellView): Option[(String, String, String)] =
    for column <- v.errorColumn if v.error.isDefined yield Fault.split(v.input, column)

  private def grid(formula: Input): HtmlElement =
    // The grid reaches past the last cell in use by spareRows and spareColumns, and always holds the selected cell,
    // so that Enter or Tab at its edge moves into a cell that is drawn.
    val size: Signal[(Int, Int)] = cells.signal.combineWith(anchor.signal).map { (cs, selected) =>
      val refs = cs.keys.flatMap(CellRef.parse).toSeq
      val rows = (refs.map(_.row + spareRows) :+ minRows :+ selected.row).max
      val columns = (refs.map(_.column.index + spareColumns) :+ minColumns :+ selected.column.index).max
      (rows, columns.min(Column.size))
    }.distinct
    // The header rows and columns stick where they are drawn when the grid doesn't scroll (see index.html), so
    // each must know how far it is from the top, or the left. They are measured whenever the grid changes size.
    val observer = new dom.ResizeObserver((entries, _) => entries.foreach(e => placeHeaders(e.target.asInstanceOf[dom.html.Table])))
    table(
      onMountUnmountCallback(c => observer.observe(c.thisNode.ref), _ => observer.disconnect()),
      inContext(t => formatting.signal.map(_.headers).distinct --> (_ => dom.window.setTimeout(() => placeHeaders(t.ref.asInstanceOf[dom.html.Table]), 0))),
      children <-- size.map { (rows, columns) =>
        val header = tr(th(cls("row", "corner")), (1 to columns).map(c => columnHeader(Column(c), formula)))
        val body = (1 to rows).map(r => tr(rowHeader(r, formula), (1 to columns).map(c => cell(CellRef(r, Column(c)), formula))))
        header +: body
      }
    )

  /**
    * Set, on the grid, how far each header row sticks from the top (`--top-1`, `--top-2`, …) and each header
    * column from the left (`--left-1`, …): below the column letters and the header rows above it, and to the
    * right of the row numbers and the header columns before it.
    */
  private def placeHeaders(table: dom.html.Table): Unit =
    val headers = formatting.now().headers
    // Those that are no longer headers don't stick: a row number, which sticks to the left, would stick to the top too.
    for i <- 1 to SheetHeaders.max do
      if i > headers.rows then table.style.removeProperty(s"--top-$i")
      if i > headers.columns then table.style.removeProperty(s"--left-$i")
    val rows = (0 until table.rows.length).map(i => table.rows(i).asInstanceOf[dom.html.TableRow])
    // NOTE sizes rather than positions: a header that has stuck is drawn away from where it would be.
    rows.headOption.foreach { letters =>
      val tops = rows.take(headers.rows).scanLeft(0.0)(_ + _.getBoundingClientRect().height).tail
      tops.zipWithIndex.foreach((top, i) => table.style.setProperty(s"--top-${i + 1}", s"${top}px"))
      val cells = (0 until letters.cells.length).map(i => letters.cells(i).asInstanceOf[dom.html.Element])
      val lefts = cells.take(headers.columns).scanLeft(0.0)(_ + _.getBoundingClientRect().width).tail
      lefts.zipWithIndex.foreach((left, i) => table.style.setProperty(s"--left-${i + 1}", s"${left}px"))
    }

  // Whether a row, or a column, is a header, and whether it is the last: a line below or beside it marks where the grid scrolls.
  private def headerRow(row: Int): Seq[Modifier[HtmlElement]] =
    val headers = formatting.signal.map(_.headers).distinct
    Seq(cls("header-row") <-- headers.map(row <= _.rows), cls("last-header-row") <-- headers.map(row == _.rows))

  private def headerColumn(column: Column): Seq[Modifier[HtmlElement]] =
    val headers = formatting.signal.map(_.headers).distinct
    Seq(cls("header-column") <-- headers.map(column.index <= _.columns), cls("last-header-column") <-- headers.map(column.index == _.columns))

  private def columnHeader(column: Column, formula: Input): HtmlElement =
    th(
      column.name,
      cls("in-range") <-- selection.signal.map(_.wholeColumns.exists(_.contains(column))),
      headerColumn(column),
      styleAttr <-- widthStyle(column).map(_ + s"left: var(--left-${column.index});"),
      onMouseDown --> { e =>
        e.preventDefault()
        val from = if e.shiftKey then anchor.now().column else column
        if !e.shiftKey then selectCell(CellRef(1, column))
        selection.set(CellRange.columns(from, column))
        focus(formula)
      },
      // The column's right edge: drag it to set the width, double-click it to fit the contents.
      div(
        cls("resize"),
        title("Drag to set the column's width; double-click to fit its contents"),
        onMouseDown --> { e =>
          e.preventDefault()
          e.stopPropagation()
          val header = e.target.asInstanceOf[dom.html.Element].parentElement
          resizing.set(Some(Resize(column, e.clientX, header.clientWidth - cellPadding)))
        },
        onDblClick --> { e =>
          e.stopPropagation()
          setWidths(columnsFor(column), None)
        }
      )
    )

  /**
    * A drag of a column's right edge.
    *
    * @param column the column whose edge is dragged.
    * @param x      where the drag started.
    * @param from   the column's width then, in pixels, without its padding.
    */
  private final case class Resize(column: Column, x: Double, from: Double)

  // Set the width of the dragged column, in whole characters, and of the other selected columns with it.
  private def endResize(r: Resize): Unit =
    resizing.set(None)
    preview.now() match {
      case Some((column, px)) if column == r.column =>
        val width = (px / characterWidth).round.toInt.max(1).min(Formatting.maxWidth)
        if formatting.now().widthOf(column).contains(width) then preview.set(None)
        else setWidths(columnsFor(column), Some(width))
      case _ => preview.set(None)
    }

  // The columns a change to `column`'s width applies to: the selected columns, if it is one of them.
  private def columnsFor(column: Column): String =
    selection.now() match {
      case range if range.wholeColumns.exists(_.contains(column)) => range.name
      case _ => column.name
    }

  private def rowHeader(row: Int, formula: Input): HtmlElement =
    th(
      cls("row"),
      row.toString,
      cls("in-range") <-- selection.signal.map(_.wholeRows.exists((a, b) => a <= row && row <= b)),
      headerRow(row),
      styleAttr(s"top: var(--top-$row);"),
      onMouseDown --> { e =>
        e.preventDefault()
        val from = if e.shiftKey then anchor.now().row else row
        if !e.shiftKey then selectCell(CellRef(row, Column(1)))
        selection.set(CellRange.rows(from, row))
        focus(formula)
      }
    )

  private def cell(ref: CellRef, formula: Input): HtmlElement =
    val view = cells.signal.map(_.get(ref.name))
    val format = formatting.signal.map(_.formatOf(ref)).distinct
    // The width of the cell's contents, in pixels, kept up to date while it is shown: a sequence fits its terms to it.
    val contentWidth: Var[Double] = Var(0)
    var element: Option[dom.html.Element] = None
    val observer = new dom.ResizeObserver((entries, _) => entries.headOption.foreach(e => contentWidth.set(e.contentRect.width)))
    td(
      cls("selected") <-- anchor.signal.map(_ == ref),
      cls("in-range") <-- selection.signal.map(_.contains(ref)),
      cls("error") <-- view.map(_.exists(_.error.isDefined)),
      cls("text") <-- view.map(_.exists(_.input.startsWith("'"))),
      cls("sequence") <-- view.map(_.exists(_.terms.isDefined)),
      cls("noted") <-- view.map(_.flatMap(notes).isDefined),
      cls("spilled") <-- view.map(_.exists(_.spilledFrom.isDefined)),
      cls("fixed") <-- formatting.signal.map(_.widthOf(ref.column).isDefined),
      cls("serif") <-- format.map(_.font.contains(FontFamily.Serif)),
      cls("mono") <-- format.map(_.font.contains(FontFamily.Mono)),
      cls("bold") <-- format.map(_.bold.contains(true)),
      cls("italic") <-- format.map(_.italic.contains(true)),
      headerRow(ref.row),
      headerColumn(ref.column),
      styleAttr <-- widthStyle(ref.column).map(_ + s"top: var(--top-${ref.row}); left: var(--left-${ref.column.index});"),
      title <-- view.map(_.flatMap(v => v.error.orElse(notes(v)).orElse(v.spilledFrom.map(spilledTip)).orElse(v.terms.map(termsTip))).getOrElse("")),
      onMountUnmountCallback(
        c => { element = Some(c.thisNode.ref); observer.observe(c.thisNode.ref) },
        _ => { element = None; observer.disconnect() }
      ),
      // A sequence's summary, as the server fits it, holds the cell open, unseen; over it, as many terms as fit.
      children <-- view.combineWith(contentWidth.signal).map {
        case (Some(v), _) if v.error.isDefined => List(span("#ERR"))
        case (Some(v), w) if v.terms.isDefined =>
          val shown = (for terms <- v.terms; e <- element if w > 0 yield fit(terms, w, e)).getOrElse(v.display)
          List(span(cls("held"), v.display), div(cls("fitted"), shown))
        case (v, _) => List(span(v.fold("")(_.display)))
      },
      onMouseDown --> { e =>
        e.preventDefault()
        if e.shiftKey then selection.set(CellRange.block(anchor.now(), ref))
        else
          selectCell(ref)
          dragging.set(true)
        focus(formula)
      },
      onMouseEnter --> { _ => if dragging.now() then selection.set(CellRange.block(anchor.now(), ref)) }
    )

  // A column with a width is that many characters wide, in the monospaced font its numbers are shown in
  // (see index.html), whatever font each cell is in; while its edge is dragged, it is as wide as the drag.
  private def widthStyle(column: Column): Signal[String] =
    formatting.signal.combineWith(preview.signal).map { (f, p) =>
      val px = p.collect { case (`column`, px) => px }.orElse(f.widthOf(column).map(_ * characterWidth))
      px.fold("")(w => s"width: ${w}px; min-width: ${w}px; max-width: ${w}px;")
    }

  // A cell's padding, left and right, in pixels (see index.html).
  private val cellPadding = 16

  // The direction of a spill, as the Spill menu names it.
  private def spillDirection(spill: Spill): String = spill match {
    case Spill.Summary => "none"
    case Spill.Down(_) => "down"
    case Spill.Right(_) => "right"
  }

  // What a cell that a sequence spills into says of itself.
  private def spilledTip(anchor: String): String = s"a term of the sequence in $anchor: type here to stop the sequence short of this cell"

  // The tip of a cell that holds a sequence: every term the browser has, which is more than the cell can usually show.
  private def termsTip(terms: Terms): String =
    val n = terms.shown.size
    val what = if terms.more then s"the first $n terms" else if n == 1 then "its only term" else s"all $n terms"
    s"$what: ${terms.summary(n)}"

  // How many terms a spill shows, or, for none, how many a new spill shows.
  private def spillCount(spill: Spill): Int = spill.count.getOrElse(10)

  /**
    * As many of a sequence's terms as fit in `width` pixels of `cell`, in its font: whole terms, with "…" after
    * them if there are more. At least the first term, which the cell clips if it is too wide.
    */
  private def fit(terms: Terms, width: Double, cell: dom.html.Element): String =
    // NOTE measured in the cell itself, by an unseen probe, so that its font and its tabular digits apply: a
    // canvas measures without the digits, which are wider, and so fits a term too many.
    val probe = dom.document.createElement("span").asInstanceOf[dom.html.Span]
    probe.className = "probe"
    cell.appendChild(probe)
    def fits(n: Int): Boolean = { probe.textContent = terms.summary(n); probe.getBoundingClientRect().width <= width }
    // The summary widens with every term, so search for the last that fits.
    @scala.annotation.tailrec
    def search(lo: Int, hi: Int): Int = if lo >= hi then lo else
      val mid = (lo + hi + 1) / 2
      if fits(mid) then search(mid, hi) else search(lo, mid - 1)
    try terms.summary(search(1, terms.shown.size))
    finally cell.removeChild(probe)

  // The width of a character in the monospaced font numbers are shown in, in pixels.
  private lazy val characterWidth: Double =
    val probe = dom.document.createElement("span").asInstanceOf[dom.html.Span]
    probe.className = "measure"
    probe.textContent = "0" * 100
    dom.document.body.appendChild(probe)
    val width = probe.getBoundingClientRect().width / 100
    dom.document.body.removeChild(probe)
    width

  // Put the cursor in the formula bar without scrolling to it. Scrolling would move the grid under a mouse
  // that is still down, and the cells it passed over would be added to the selection as if dragged.
  // Focus the formula bar. If the anchor cell's formula doesn't parse, select its fault, ready to be corrected.
  private def focus(formula: Input): Unit =
    formula.ref.focus(new dom.FocusOptions { preventScroll = true })
    cells.now().get(anchor.now().name).filter(_.input == draft.now()).flatMap(faultIn).foreach { (before, at, _) =>
      // NOTE after the value is in place: the formula bar takes the draft as it is rendered.
      dom.window.setTimeout(() => formula.ref.setSelectionRange(before.length, before.length + at.length), 0)
    }

  private def selectCell(ref: CellRef): Unit =
    anchor.set(ref)
    selection.set(CellRange.cell(ref))
    draft.set(cells.now().get(ref.name).fold("")(_.input))

  private def commit(next: CellRef => CellRef): Unit =
    val ref = anchor.now()
    val text = draft.now()
    if text.trim != cells.now().get(ref.name).fold("")(_.input) then
      send(FetchStream.put(url(s"cells/${ref.name}"), _.body(CellUpdate(text).toJson), json))
    selectCell(next(ref))

  private def applyFormat(format: Format): Unit =
    send(FetchStream.post(url("formats"), _.body(FormatUpdate(selection.now(), format).toJson), json))

  private def clearFormats(): Unit =
    send(FetchStream(_.DELETE, url(s"formats/${selection.now().name}")))

  private def setHeaders(headers: SheetHeaders): Unit =
    send(FetchStream.put(url("headers"), _.body(headers.toJson), json))

  private def setWidth(width: Option[Int]): Unit =
    selection.now().wholeColumns.flatMap(_.headOption).foreach(_ => setWidths(selection.now().name, width))

  // Set the width of a column, or of a range of whole columns such as B:D.
  private def setWidths(columns: String, width: Option[Int]): Unit =
    send(FetchStream.put(url(s"columns/$columns/width"), _.body(WidthUpdate(width).toJson), json))

  private def send(request: => EventStream[String]): Unit = requests.emit(() => request.recoverToTry)

  private def url(path: String): String = s"/${Api.prefix}/$path"

  private def json(options: FetchOptions[dom.BodyInit]): Unit = options.headers("Content-Type" -> "application/json")

  private def below(ref: CellRef): CellRef = CellRef(ref.row + 1, ref.column)

  private def rightOf(ref: CellRef): CellRef =
    if ref.column.index < Column.size then CellRef(ref.row, Column(ref.column.index + 1)) else ref

  private def received(response: Try[String]): Unit =
    // A dragged width is shown until the sheet comes back with it, or with why it wasn't set.
    if resizing.now().isEmpty then preview.set(None)
    response match {
    case Success(body) =>
      body.fromJson[SheetView] match {
        case Right(sheet) =>
          cells.set(sheet.cells.map(c => c.ref -> c).toMap)
          formatting.set(sheet.formatting)
          sheetName.set(sheet.name)
          problem.set(None)
        case Left(_) => problem.set(Some(s"The server said: $body"))
      }
    case Failure(e) => problem.set(Some(s"Can't reach the server: ${e.getMessage}"))
    }
