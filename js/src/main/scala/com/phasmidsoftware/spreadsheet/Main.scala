package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, CellView, SheetView}
import com.raquo.laminar.api.L.*
import org.scalajs.dom
import zio.json.*

import scala.util.{Failure, Success, Try}

/**
  * The browser UI: a grid of cells and a formula bar.
  *
  * Click a cell to select it, type into the formula bar, then press Enter (move down) or Tab (move right)
  * to send the input to the server, which evaluates it with Number and returns the whole sheet.
  * Escape abandons the edit.
  */
object Main:
  private val minRows = 20
  private val minColumns = 8

  // The sheet as last returned by the server, keyed by cell name ("A1").
  private val cells: Var[Map[String, CellView]] = Var(Map.empty)
  private val selected: Var[CellRef] = Var(CellRef("A1"))
  private val draft: Var[String] = Var("")
  // The sheet's name, as the server has it.
  private val sheetName: Var[String] = Var("")
  // A problem talking to the server, if there is one.
  private val problem: Var[Option[String]] = Var(None)
  private val updates: EventBus[(CellRef, String)] = EventBus()

  def main(args: Array[String]): Unit =
    renderOnDomContentLoaded(dom.document.getElementById("app"), app)

  private def app: HtmlElement =
    val formula = formulaInput
    div(
      FetchStream.get(s"/${Api.prefix}/sheet").recoverToTry --> (received(_)),
      updates.events.flatMapSwitch { case (ref, text) =>
        FetchStream.put(s"/${Api.prefix}/cells/${ref.name}", _.body(CellUpdate(text).toJson), _.headers("Content-Type" -> "application/json")).recoverToTry
      } --> (received(_)),
      headerTag(
        h1("Number Spreadsheet", span(cls("sheet-name"), child.text <-- sheetName.signal)),
        div(cls("bar"), span(cls("ref"), child.text <-- selected.signal.map(_.name)), formula),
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
          case "Escape" => select(selected.now())
          case _ =>
        }
      }
    )

  private def messageLine: HtmlElement =
    val message: Signal[Either[String, String]] =
      problem.signal.combineWith(selected.signal, cells.signal).map { (p, ref, cs) =>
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
        val header = tr(th(cls("row")), (1 to columns).map(c => th(Column(c).name)))
        val body = (1 to rows).map(r => tr(th(cls("row"), r.toString), (1 to columns).map(c => cell(CellRef(r, Column(c)), formula))))
        header +: body
      }
    )

  private def cell(ref: CellRef, formula: Input): HtmlElement =
    val view = cells.signal.map(_.get(ref.name))
    td(
      cls("selected") <-- selected.signal.map(_ == ref),
      cls("error") <-- view.map(_.exists(_.error.isDefined)),
      title <-- view.map(_.flatMap(_.error).getOrElse("")),
      child.text <-- view.map(_.fold("")(v => if v.error.isDefined then "#ERR" else v.display)),
      onClick --> { _ => select(ref); formula.ref.focus() }
    )

  private def select(ref: CellRef): Unit =
    selected.set(ref)
    draft.set(cells.now().get(ref.name).fold("")(_.input))

  private def commit(next: CellRef => CellRef): Unit =
    val ref = selected.now()
    val text = draft.now()
    if text.trim != cells.now().get(ref.name).fold("")(_.input) then updates.emit(ref -> text)
    select(next(ref))

  private def below(ref: CellRef): CellRef = CellRef(ref.row + 1, ref.column)

  private def rightOf(ref: CellRef): CellRef =
    if ref.column.index < Column.size then CellRef(ref.row, Column(ref.column.index + 1)) else ref

  private def received(response: Try[String]): Unit = response match {
    case Success(body) =>
      body.fromJson[SheetView] match {
        case Right(sheet) =>
          cells.set(sheet.cells.map(c => c.ref -> c).toMap)
          sheetName.set(sheet.name)
          problem.set(None)
        case Left(_) => problem.set(Some(s"The server said: $body"))
      }
    case Failure(e) => problem.set(Some(s"Can't reach the server: ${e.getMessage}"))
  }
