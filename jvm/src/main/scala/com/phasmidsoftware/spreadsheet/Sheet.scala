package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Valuable
import com.phasmidsoftware.number.expression.expr.Noop
import com.phasmidsoftware.number.expression.parse.ExpressionParser
import com.phasmidsoftware.spreadsheet.Api.{CellView, SheetView}

import scala.util.Try

/**
  * The server's spreadsheet: what the user typed into each cell, and what it evaluated to.
  *
  * Cells that evaluate are held in `elements`; cells whose input could not be parsed are held in `errors`.
  * Each cell is in exactly one of the two, and `inputs` has an entry for every non-empty cell.
  */
final case class Sheet private (inputs: Map[CellRef, String], errors: Map[CellRef, String], elements: Elements):

  /**
    * This sheet with the cell `ref` set to `input`, evaluated with Number. A blank input clears the cell.
    */
  def updated(ref: CellRef, input: String): Sheet =
    val trimmed = input.trim
    val cleared = Sheet(inputs - ref, errors - ref, elements.removed(ref.row, ref.column))
    if trimmed.isEmpty then cleared
    else Sheet.evaluate(trimmed) match {
      case Right(v) => cleared.copy(inputs = cleared.inputs.updated(ref, trimmed), elements = cleared.elements.updated(ref.row, ref.column, v))
      case Left(e) => cleared.copy(inputs = cleared.inputs.updated(ref, trimmed), errors = cleared.errors.updated(ref, e))
    }

  /**
    * The non-empty cells, in row then column order, as the browser shows them.
    */
  def view: SheetView = SheetView(inputs.keys.toList.sorted.map(cell))

  /**
    * One cell as the browser shows it.
    */
  def cell(ref: CellRef): CellView =
    val input = inputs.getOrElse(ref, "")
    elements(ref.row, ref.column) match {
      case Some(v) => CellView(ref.name, input, v.render, None)
      case None => CellView(ref.name, input, "", errors.get(ref))
    }

  /**
    * The evaluated cells, for rendering as text with [[Spreadsheet]].
    */
  def spreadsheet: Spreadsheet = Spreadsheet(elements)

object Sheet:
  val empty: Sheet = Sheet(Map.empty, Map.empty, Elements.empty)

  /**
    * Parse `input` as a Number expression (the same syntax as the `math` interpolator) and simplify it.
    *
    * @return the simplified expression, or a message saying why it could not be parsed or simplified.
    */
  def evaluate(input: String): Either[String, Valuable] =
    ExpressionParser.parse(input) match {
      case Noop(message) => Left(message)
      case expression => Try(expression.simplify).toEither.left.map(e => Option(e.getMessage).getOrElse(e.toString))
    }
