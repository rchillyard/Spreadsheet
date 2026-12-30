package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Renderable

/**
  * The elements of a spreadsheet: a sparse map from (row, column) to value, where an empty cell has no entry.
  * Rows are numbered from 1, as are columns (see [[Column]]).
  *
  * The representation is opaque: outside this file, elements can only be read individually,
  * by row, or by column, through the extension methods below.
  */
opaque type Elements = Map[(Int, Int), Renderable]

object Elements:
  /**
    * A spreadsheet with no elements.
    */
  val empty: Elements = Map.empty

  /**
    * Build elements from (row, column) -> value pairs.
    *
    * @throws IllegalArgumentException if any row is less than 1.
    */
  def apply(cells: ((Int, Column), Renderable)*): Elements =
    cells.map { case ((r, c), v) => (checkRow(r), c.index) -> v }.toMap

  /**
    * Build elements from rows of values, starting at row 1 and column A.
    */
  def fromRows(rows: Seq[Seq[Renderable]]): Elements =
    (for
      (row, r) <- rows.zipWithIndex
      (v, c) <- row.zipWithIndex
    yield (r + 1, Column(c + 1).index) -> v).toMap

  private def checkRow(r: Int): Int =
    require(r >= 1, s"row out of range: $r")
    r

  extension (es: Elements)
    /**
      * The value at the given row and column, or `None` if that cell is empty.
      */
    def apply(r: Int, c: Column): Option[Renderable] = es.get((r, c.index))

    /**
      * The non-empty cells in row `r`, keyed by column.
      */
    def row(r: Int): Map[Column, Renderable] =
      es.collect { case ((`r`, c), v) => Column(c) -> v }

    /**
      * The non-empty cells in column `c`, keyed by row.
      */
    def column(c: Column): Map[Int, Renderable] =
      es.collect { case ((r, c.index), v) => r -> v }

    /**
      * The last row and last column that contain a value, or `None` if there are no elements.
      */
    def bounds: Option[(Int, Column)] =
      Option.when(es.nonEmpty)((es.keys.map(_._1).max, Column(es.keys.map(_._2).max)))

    /**
      * These elements with the cell at row `r` and column `c` set to `v`.
      *
      * @throws IllegalArgumentException if `r` is less than 1.
      */
    def updated(r: Int, c: Column, v: Renderable): Elements = es.updated((checkRow(r), c.index), v)

    /**
      * These elements with the cell at row `r` and column `c` emptied.
      */
    def removed(r: Int, c: Column): Elements = es.removed((r, c.index))
