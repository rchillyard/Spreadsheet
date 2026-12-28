package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, CellView, FormatUpdate, SheetView, WidthUpdate}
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
  * exactly or as decimals, choose how fractions are written, and, for whole columns, fix their width.
  */
object Main:
  private val minRows = 20
  private val minColumns = 8

  // The sheet as last returned by the server, keyed by cell name ("A1").
  private val cells: Var[Map[String, CellView]] = Var(Map.empty)
  private val formatting: Var[Formatting] = Var(Formatting.empty)
  // The cell the formula bar edits, and the corner a selection is extended from.
  private val anchor: Var[CellRef] = Var(CellRef("A1"))
  // The cells the format bar applies to; it always includes the anchor.
  private val selection: Var[CellRange] = Var(CellRange("A1"))
  // Whether the mouse is down on a cell, extending the selection as it moves.
  private val dragging: Var[Boolean] = Var(false)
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
    div(
      FetchStream.get(url("sheet")).recoverToTry --> (received(_)),
      requests.events.flatMapSwitch(_()) --> (received(_)),
      documentEvents(_.onMouseUp) --> (_ => dragging.set(false)),
      headerTag(
        h1("Number Spreadsheet", span(cls("sheet-name"), child.text <-- sheetName.signal)),
        div(cls("bar"), span(cls("ref"), child.text <-- anchor.signal.map(_.name)), formula),
        formatBar,
        messageLine
      ),
      div(cls("grid-wrap"), grid(formula))
    )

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

  private def messageLine: HtmlElement =
    val message: Signal[Either[String, String]] =
      problem.signal.combineWith(anchor.signal, cells.signal).map { (p, ref, cs) =>
        p.map(Left(_))
          .orElse(cs.get(ref.name).flatMap(_.error).map(e => Left(s"${ref.name}: $e")))
          .getOrElse(Right("Values stay exact where Number can keep them so: try 1/3 + 1/6, sqrt(2) or pi/2, and refer to other cells, as in A1 + B2."))
      }
    div(cls("message"), cls("error") <-- message.map(_.isLeft), child.text <-- message.map(_.merge))

  private def grid(formula: Input): HtmlElement =
    val size: Signal[(Int, Int)] = cells.signal.map { cs =>
      val refs = cs.keys.flatMap(CellRef.parse)
      ((refs.map(_.row) ++ Seq(minRows)).max, (refs.map(_.column.index) ++ Seq(minColumns)).max)
    }.distinct
    table(
      children <-- size.map { (rows, columns) =>
        val header = tr(th(cls("row")), (1 to columns).map(c => columnHeader(Column(c), formula)))
        val body = (1 to rows).map(r => tr(rowHeader(r, formula), (1 to columns).map(c => cell(CellRef(r, Column(c)), formula))))
        header +: body
      }
    )

  private def columnHeader(column: Column, formula: Input): HtmlElement =
    th(
      column.name,
      cls("in-range") <-- selection.signal.map(_.wholeColumns.exists(_.contains(column))),
      styleAttr <-- widthStyle(column),
      onMouseDown --> { e =>
        e.preventDefault()
        val from = if e.shiftKey then anchor.now().column else column
        if !e.shiftKey then selectCell(CellRef(1, column))
        selection.set(CellRange.columns(from, column))
        formula.ref.focus()
      }
    )

  private def rowHeader(row: Int, formula: Input): HtmlElement =
    th(
      cls("row"),
      row.toString,
      cls("in-range") <-- selection.signal.map(_.wholeRows.exists((a, b) => a <= row && row <= b)),
      onMouseDown --> { e =>
        e.preventDefault()
        val from = if e.shiftKey then anchor.now().row else row
        if !e.shiftKey then selectCell(CellRef(row, Column(1)))
        selection.set(CellRange.rows(from, row))
        formula.ref.focus()
      }
    )

  private def cell(ref: CellRef, formula: Input): HtmlElement =
    val view = cells.signal.map(_.get(ref.name))
    td(
      cls("selected") <-- anchor.signal.map(_ == ref),
      cls("in-range") <-- selection.signal.map(_.contains(ref)),
      cls("error") <-- view.map(_.exists(_.error.isDefined)),
      cls("text") <-- view.map(_.exists(_.input.startsWith("'"))),
      cls("fixed") <-- formatting.signal.map(_.widthOf(ref.column).isDefined),
      styleAttr <-- widthStyle(ref.column),
      title <-- view.map(_.flatMap(_.error).getOrElse("")),
      child.text <-- view.map(_.fold("")(v => if v.error.isDefined then "#ERR" else v.display)),
      onMouseDown --> { e =>
        e.preventDefault()
        if e.shiftKey then selection.set(CellRange.block(anchor.now(), ref))
        else
          selectCell(ref)
          dragging.set(true)
        formula.ref.focus()
      },
      onMouseEnter --> { _ => if dragging.now() then selection.set(CellRange.block(anchor.now(), ref)) }
    )

  // A column with a width is that many characters wide, in a monospaced font (see index.html).
  private def widthStyle(column: Column): Signal[String] =
    formatting.signal.map(_.widthOf(column).fold("")(w => s"width: ${w}ch; min-width: ${w}ch; max-width: ${w}ch;"))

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

  private def setWidth(width: Option[Int]): Unit =
    selection.now().wholeColumns.flatMap(_.headOption).foreach { _ =>
      send(FetchStream.put(url(s"columns/${selection.now().name}/width"), _.body(WidthUpdate(width).toJson), json))
    }

  private def send(request: => EventStream[String]): Unit = requests.emit(() => request.recoverToTry)

  private def url(path: String): String = s"/${Api.prefix}/$path"

  private def json(options: FetchOptions[dom.BodyInit]): Unit = options.headers("Content-Type" -> "application/json")

  private def below(ref: CellRef): CellRef = CellRef(ref.row + 1, ref.column)

  private def rightOf(ref: CellRef): CellRef =
    if ref.column.index < Column.size then CellRef(ref.row, Column(ref.column.index + 1)) else ref

  private def received(response: Try[String]): Unit = response match {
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
