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
  * @param inputs the formula in each non-empty cell, trimmed.
  */
final case class Sheet private (inputs: Map[CellRef, String]):

  /**
    * This sheet with the cell `ref` set to `input`. A blank input clears the cell.
    */
  def updated(ref: CellRef, input: String): Sheet =
    val trimmed = input.trim
    if trimmed.isEmpty then Sheet(inputs - ref) else Sheet(inputs.updated(ref, trimmed))

  /**
    * The non-empty cells, in row then column order, as the browser shows them.
    */
  def view: SheetView =
    val calculation = Sheet.Calculation(inputs)
    SheetView(inputs.keys.toList.sorted.map(ref => calculation.cell(ref, inputs(ref))))

  /**
    * One cell as the browser shows it.
    */
  def cell(ref: CellRef): CellView = Sheet.Calculation(inputs).cell(ref, inputs.getOrElse(ref, ""))

  /**
    * The cells that evaluate, for rendering as text with [[Spreadsheet]].
    */
  def spreadsheet: Spreadsheet =
    val calculation = Sheet.Calculation(inputs)
    Spreadsheet(Elements(inputs.keys.toSeq.flatMap(ref => calculation.value(ref).toOption.map((ref.row, ref.column) -> _)) *))

object Sheet:
  val empty: Sheet = Sheet(Map.empty)

  /**
    * Parse and evaluate a formula that refers to no other cell.
    *
    * @return its value, or a message saying why it could not be parsed or evaluated.
    */
  def evaluate(input: String): Either[String, Eager] = Calculation(Map.empty).evaluate(input)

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
    * @param inputs the formula in each non-empty cell.
    */
  private class Calculation(inputs: Map[CellRef, String]):
    // The cells being resolved, innermost first: the chain of references that led to the current cell.
    private var resolving: List[CellRef] = Nil
    // For each cell found to be on a cycle, the cycle, starting from that cell.
    private val cycles = mutable.Map.empty[CellRef, List[CellRef]]
    private val results = mutable.Map.empty[CellRef, Either[String, Eager]]
    private val parser = new PlainParser(resolve)

    def cell(ref: CellRef, input: String): CellView = value(ref) match {
      case Right(v) => CellView(ref.name, input, v.render, None)
      case Left(e) => CellView(ref.name, input, "", Some(e))
    }

    /**
      * The value of the cell `ref`: 0 if it is empty, or its formula evaluated.
      */
    def value(ref: CellRef): Either[String, Eager] =
      results.get(ref) match {
        case Some(result) => result
        case None =>
          val result = inputs.get(ref).fold(Right(WholeNumber(0)))(input => evaluateAs(ref, input))
          results.put(ref, result)
          result
      }

    def evaluate(input: String): Either[String, Eager] = evaluate(None, input)

    private def evaluate(maybeRef: Option[CellRef], input: String): Either[String, Eager] = parser(input) match {
      case Failure(e) => Left(message(e))
      case Success(x) => Try(x.materialize).toEither.left.map(e => explain(maybeRef, x.references, e))
    }

    private def evaluateAs(ref: CellRef, input: String): Either[String, Eager] =
      resolving = ref :: resolving
      try evaluate(Some(ref), input)
      finally resolving = resolving.tail

    // Only references to this sheet resolve; a reference to another sheet, such as Sheet2!A1, has no value.
    // A reference to a cell that is already being resolved closes a cycle, so it has no value either.
    private def resolve(r: CellReference): Option[Valuable] =
      if r.sheet.isDefined then None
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
      */
    private def explain(maybeRef: Option[CellRef], references: Set[CellReference], e: Throwable): String =
      val local = references.filter(_.sheet.isEmpty).flatMap(r => CellRef.parse(r.cell)).toList.sorted
      val failed = local.filter(ref => results.get(ref).exists(_.isLeft))
      val other = references.filter(_.sheet.isDefined).toList.sorted
      maybeRef.flatMap(cycles.get) match {
        case Some(cycle) => s"circular reference: ${(cycle :+ cycle.head).map(_.name).mkString(" → ")}"
        case None if failed.nonEmpty => s"refers to ${failed.map(_.name).mkString(", ")}, which can't be evaluated"
        case None if other.nonEmpty => s"other sheets aren't supported yet: ${other.map(_.render).mkString(", ")}"
        case None => message(e)
      }

    private def message(e: Throwable): String = Option(e.getMessage).getOrElse(e.toString)
