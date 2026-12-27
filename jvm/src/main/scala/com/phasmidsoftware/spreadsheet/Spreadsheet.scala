package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Renderable

case class Spreadsheet(elements: Elements) extends Renderable:
  /**
    * Render the spreadsheet as a text grid, from row 1 and column A to the last row and column with a value.
    *
    * The first line gives the column names and each following line starts with its row number.
    * Every column is right-aligned to its widest entry, and empty cells are blank.
    * An empty spreadsheet renders as the empty string.
    */
  def render: String = elements.bounds match {
    case None => ""
    case Some((lastRow, lastColumn)) =>
      val columns = (1 to lastColumn.index).map(Column(_))
      val header = "" +: columns.map(_.name)
      val rows = (1 to lastRow).map { r =>
        val row = elements.row(r)
        r.toString +: columns.map(c => row.get(c).fold("")(_.render))
      }
      val lines = header +: rows
      val widths = lines.transpose.map(_.map(Spreadsheet.width).max)
      lines.map(_.zip(widths).map(Spreadsheet.padLeft).mkString("  ").stripTrailing).mkString("\n")
  }

object Spreadsheet:
  /**
    * The displayed width of `s`, counting each Unicode character once (e.g. 𝛑 is one character but two `Char`s).
    */
  private def width(s: String): Int = s.codePointCount(0, s.length)

  private def padLeft(s: String, w: Int): String = " " * (w - width(s)) + s
