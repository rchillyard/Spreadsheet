package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Eager, WholeNumber}

/**
  * A sheet's values as CSV, to send to someone else, where the sheet's own file holds its formulas.
  *
  * Each cell is written in one of two ways:
  *  - [[Export.Values.Shown]]: as the cell shows it, in its format, at full width, as Number writes it: `⅓`, `½𝛑`,
  *    `9.810(5)`, `67.65(41) m`. Faithful to the screen, but other programs read these as text.
  *  - [[Export.Values.Numbers]]: as a plain decimal, the number the cell shows without its notation, which other
  *    programs read as a number: `0.3333333333333333`, `90` for ½𝛑 shown in degrees, `9.81` for `9.810(5)`, and
  *    `67.65` for `67.65(41) m`. Exactness, uncertainty and units are lost. A value that has no real decimal, such
  *    as `2i` or `∞`, is written as it is shown.
  *
  * In both, text is written without its apostrophe, a sequence as the cell shows it, and a cell with an error is
  * left empty. The file starts with a UTF-8 byte order mark, so that Excel reads `𝛑`, `²` and `±` as they are.
  */
object Export:
  /**
    * How a cell's value is written.
    */
  enum Values:
    case Shown, Numbers

  object Values:
    /**
      * The way of writing values that a request names: "shown" or "numbers".
      */
    def parse(s: String): Option[Values] = values.find(_.toString.equalsIgnoreCase(s))

  /**
    * The byte order mark that tells Excel a CSV file is UTF-8.
    */
  val byteOrderMark: String = "\uFEFF"

  /**
    * The values of `sheet` as CSV, written as `values` says.
    */
  def csv(sheet: Sheet, values: Values): String = byteOrderMark + SheetFile.grid(sheet.exported(values))

  /**
    * The name of the file an export of the sheet called `name` is offered as: `budget-shown.csv`.
    */
  def fileName(name: String, values: Values): String = s"$name-${values.toString.toLowerCase}.csv"

  /**
    * The number `e` as a plain decimal that other programs read: a whole number in all its digits, and any
    * other real number as the nearest `Double`, written without an exponent where it is a whole number of
    * fewer than 16 digits. None if it has no real decimal, as `2i` or `∞` hasn't.
    */
  def decimal(e: Eager): Option[String] = e match {
    case w: WholeNumber => Some(w.render)
    case _ =>
      e.approximation(true).map(_.asDouble).filter(_.isFinite).map { d =>
        if d == math.rint(d) && math.abs(d) < 1e15 then d.toLong.toString else d.toString
      }
  }
