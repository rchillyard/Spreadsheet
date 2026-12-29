package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.{CellReference, Valuable}
import com.phasmidsoftware.number.algebra.eager.{Eager, WholeNumber}
import com.phasmidsoftware.number.expression.parse.PlainParser
import com.phasmidsoftware.spreadsheet.Api.{CellView, SheetView}

import scala.collection.mutable
import scala.util.{Failure, Success, Try}

/**
  * The server's spreadsheet: what the user typed into each non-empty cell.
  *
  * A cell holds a formula in Number's plain syntax, such as `1/3`, `pi/2`, `sqrt(2)` or `A1 * 2 + B3`.
  * Values are not stored: each time the sheet is viewed, every formula is parsed again and evaluated
  * against the others, so a change to one cell is seen by every cell that refers to it.
  *
  * An empty cell counts as 0, as in other spreadsheets.
  *
  * A cell whose input starts with an apostrophe holds text, as in other spreadsheets: `'Total` shows
  * `Total`. It has no value, so a formula that refers to it can't be evaluated.
  *
  * A cell can hold a sequence, such as `primes` or `convergents(pi)` (see [[Sequences]]): it shows its first
  * terms. Like text, it has no single value, so a formula that refers to it can't be evaluated.
  *
  * A formula can name the sheet it is on, as in `Sheet1!A1`, which means the same as `A1`.
  *
  * @param name   the sheet's name, as a formula would write it before "!": a letter or underscore, then
  *               letters, digits and underscores.
  * @param inputs     the formula in each non-empty cell, trimmed.
  * @param formatting the formats applied to the cells, and the columns' widths.
  */
final case class Sheet private (name: String, inputs: Map[CellRef, String], formatting: Formatting):

  /**
    * This sheet with the cell `ref` set to `input`. A blank input clears the cell.
    */
  def updated(ref: CellRef, input: String): Sheet =
    val trimmed = input.trim
    copy(inputs = if trimmed.isEmpty then inputs - ref else inputs.updated(ref, trimmed))

  /**
    * This sheet with `format` applied to `range`.
    */
  def formatted(range: CellRange, format: Format): Sheet = copy(formatting = formatting.applied(range, format))

  /**
    * This sheet with the formats of `range` cleared.
    */
  def cleared(range: CellRange): Sheet = copy(formatting = formatting.cleared(range))

  /**
    * This sheet with the width of `column` set, or left to fit its contents.
    *
    * @throws IllegalArgumentException if the width is out of range.
    */
  def withWidth(column: Column, width: Option[Int]): Sheet = copy(formatting = formatting.withWidth(column, width))

  /**
    * This sheet with all of `formatting` in place of its own.
    */
  def withFormatting(formatting: Formatting): Sheet = copy(formatting = formatting)

  /**
    * The non-empty cells, in row then column order, as the browser shows them.
    */
  def view: SheetView =
    val calculation = Sheet.Calculation(name, inputs, formatting)
    SheetView(name, inputs.keys.toList.sorted.map(ref => calculation.cell(ref, inputs(ref))), formatting)

  /**
    * One cell as the browser shows it.
    */
  def cell(ref: CellRef): CellView = Sheet.Calculation(name, inputs, formatting).cell(ref, inputs.getOrElse(ref, ""))

  /**
    * The cells that evaluate, for rendering as text with [[Spreadsheet]].
    */
  def spreadsheet: Spreadsheet =
    val calculation = Sheet.Calculation(name, inputs, formatting)
    Spreadsheet(Elements(inputs.keys.toSeq.flatMap(ref => calculation.value(ref).toOption.map((ref.row, ref.column) -> _)) *))

object Sheet:
  /**
    * The name of a sheet that hasn't been given one, as in other spreadsheets.
    */
  val defaultName: String = "Sheet1"

  val empty: Sheet = Sheet(defaultName, Map.empty, Formatting.empty)

  /**
    * An empty sheet with the given name.
    *
    * @throws IllegalArgumentException if `name` is not a valid sheet name.
    */
  def named(name: String): Sheet =
    require(isValidName(name), s"invalid sheet name: '$name'")
    Sheet(name, Map.empty, Formatting.empty)

  /**
    * Whether `name` can be written before "!" in a formula: a letter or underscore, then letters, digits
    * and underscores, as Number's CellReference reads it.
    */
  def isValidName(name: String): Boolean = CellReference.parse(s"$name!A1").exists(_.sheet.contains(name))

  /**
    * Parse and evaluate a formula that refers to no other cell.
    *
    * @return its value, or a message saying why it could not be parsed or evaluated.
    */
  def evaluate(input: String): Either[String, Eager] = Calculation(defaultName, Map.empty, Formatting.empty).evaluate(input)

  /**
    * Whether a cell's input is text rather than a formula: it starts with an apostrophe.
    */
  def isText(input: String): Boolean = input.startsWith("'")

  /**
    * The text that a text cell shows: its input without the apostrophe.
    */
  def text(input: String): String = input.drop(1)

  /**
    * One evaluation of every cell in a sheet.
    *
    * Each cell is evaluated at most once and its result kept, so a cell that many others refer to is not
    * evaluated again for each of them. A circular reference is caught as Number's `ExternalSpec` shows:
    * the resolver evaluates a cell while that cell is marked as being resolved, and answers `None` for a
    * cell that is already being resolved, so evaluation ends instead of going round the cycle.
    *
    * NOTE this holds mutable state, so use a new one for each view of the sheet, from one thread.
    *
    * @param name   the sheet's name, so that a reference such as `Sheet1!A1` to this sheet resolves.
    * @param inputs     the formula in each non-empty cell.
    * @param formatting how each cell is shown.
    */
  private class Calculation(name: String, inputs: Map[CellRef, String], formatting: Formatting):
    // The cells being resolved, innermost first: the chain of references that led to the current cell.
    private var resolving: List[CellRef] = Nil
    // For each cell found to be on a cycle, the cycle, starting from that cell.
    private val cycles = mutable.Map.empty[CellRef, List[CellRef]]
    private val results = mutable.Map.empty[CellRef, Either[String, Eager]]
    private val parser = new PlainParser(resolve)

    def cell(ref: CellRef, input: String): CellView =
      val format = formatting.formatOf(ref)
      val width = formatting.widthOf(ref.column)
      if Sheet.isText(input) then CellView(ref.name, input, Sheet.text(input), None)
      else Sequences.parse(input) match {
        case Some(sequence) =>
          val terms = Sequences.terms(sequence, format)
          CellView(ref.name, input, Sequences.summary(terms, width), None, terms = Some(terms))
        case None => value(ref) match {
          case Right(v) =>
            val shown = Display.shown(v, format, width)
            CellView(ref.name, input, shown.text, None, shown.note, Some(shown.unit))
          case Left(e) => CellView(ref.name, input, "", Some(e))
        }
      }

    /**
      * The value of the cell `ref`: 0 if it is empty, its formula evaluated, or none if it holds text or a
      * sequence.
      */
    def value(ref: CellRef): Either[String, Eager] =
      results.get(ref) match {
        case Some(result) => result
        case None =>
          val result = inputs.get(ref).fold(Right(WholeNumber(0))) { input =>
            holding(input).fold(evaluateAs(ref, input))(what => Left(s"${ref.name} holds $what"))
          }
          results.put(ref, result)
          result
      }

    def evaluate(input: String): Either[String, Eager] = evaluate(None, input)

    // A cell's error is logged (see ErrorLog) with the exception's own message, if it is a root cause: not if
    // the cell only refers to a cell that can't be evaluated, which is logged in its place.
    private def evaluate(maybeRef: Option[CellRef], input: String): Either[String, Eager] =
      def log(e: Throwable): Unit = maybeRef.foreach(ErrorLog.report(_, input, e))
      parser(input) match {
        case Failure(e) =>
          log(e)
          Left(message(e))
        case Success(x) => Try(x.materialize).toEither.left.map { e =>
          val (explanation, isRootCause) = explain(maybeRef, x.references, e)
          if isRootCause then log(e)
          explanation
        }
      }

    private def evaluateAs(ref: CellRef, input: String): Either[String, Eager] =
      resolving = ref :: resolving
      try evaluate(Some(ref), input)
      finally resolving = resolving.tail

    // A reference resolves if it is to this sheet, either with no sheet name or with this sheet's name.
    // A reference to a cell that is already being resolved closes a cycle, so it has no value.
    //
    // TEMPORARY: a reference to another sheet, such as Sheet2!A1, has no value, because the server holds only
    // one sheet. Once it holds several, this should look the reference up in the sheet it names.
    private def resolve(r: CellReference): Option[Valuable] =
      if !isLocal(r) then None
      else CellRef.parse(r.cell).flatMap { ref =>
        if resolving.contains(ref) then
          val cycle = resolving.reverse.dropWhile(_ != ref)
          cycle.indices.foreach(i => cycles(cycle(i)) = cycle.drop(i) ++ cycle.take(i))
          None
        else value(ref).toOption
      }

    /**
      * Why a formula with these references could not be evaluated: the cell is on a cycle, it refers to a
      * cell that has an error, it refers to another sheet, or whatever Number said.
      *
      * @return the explanation, and whether the error starts here: false only if the cell refers to one that
      *         can't be evaluated.
      */
    private def explain(maybeRef: Option[CellRef], references: Set[CellReference], e: Throwable): (String, Boolean) =
      val local = references.filter(isLocal).flatMap(r => CellRef.parse(r.cell)).toList.sorted
      val (held, failed) = local.filter(ref => results.get(ref).exists(_.isLeft)).partition(ref => inputs.get(ref).flatMap(holding).isDefined)
      val other = references.filterNot(isLocal).toList.sorted
      maybeRef.flatMap(cycles.get) match {
        case Some(cycle) => s"circular reference: ${(cycle :+ cycle.head).map(_.name).mkString(" → ")}" -> true
        case None if failed.nonEmpty => s"refers to ${failed.map(_.name).mkString(", ")}, which can't be evaluated" -> false
        case None if held.nonEmpty => s"refers to ${held.map(_.name).mkString(", ")}, which ${holds(held)}" -> true
        case None if other.nonEmpty => s"other sheets aren't supported yet: ${other.map(_.render).mkString(", ")}" -> true
        case None => message(e) -> true
      }

    private def isLocal(r: CellReference): Boolean = r.sheet.forall(_ == name)

    // What a cell holds instead of a value, if it holds text or a sequence: "text" or "a sequence".
    private def holding(input: String): Option[String] =
      if Sheet.isText(input) then Some("text")
      else Sequences.parse(input).map(_ => "a sequence")

    // What the cells `refs` hold instead of values, as the end of "refers to A1, B1, which …".
    private def holds(refs: List[CellRef]): String =
      val what = refs.flatMap(ref => inputs.get(ref).flatMap(holding)).distinct
      (refs.size, what) match {
        case (1, List(w)) => s"holds $w"
        case (_, List("text")) => "hold text"
        case (_, List(_)) => "hold sequences"
        case _ => "hold text or sequences"
      }

    private def message(e: Throwable): String = Option(e.getMessage).getOrElse(e.toString)
