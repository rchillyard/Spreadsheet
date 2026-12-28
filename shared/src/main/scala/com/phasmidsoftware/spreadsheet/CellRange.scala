package com.phasmidsoftware.spreadsheet

import zio.json.JsonCodec

/**
  * A rectangle of cells: one cell (`B3`), a block (`A1:C5`), whole columns (`B:B`, `B:D`) or whole
  * rows (`3:3`, `3:5`).
  *
  * Whole columns and rows have no end, so they also cover cells filled in later.
  *
  * @param rows    the first and last row, or `None` for every row.
  * @param columns the first and last column, or `None` for every column.
  */
final case class CellRange private (rows: Option[(Int, Int)], columns: Option[(Column, Column)]):

  /**
    * Whether the cell `ref` is in this range.
    */
  def contains(ref: CellRef): Boolean =
    rows.forall((a, b) => a <= ref.row && ref.row <= b) &&
      columns.forall((a, b) => a.index <= ref.column.index && ref.column.index <= b.index)

  /**
    * Whether every cell of `that` is in this range.
    */
  def covers(that: CellRange): Boolean =
    def within[T](outer: Option[(T, T)], inner: Option[(T, T)])(index: T => Int): Boolean = (outer, inner) match {
      case (None, _) => true
      case (Some(_), None) => false
      case (Some((a, b)), Some((c, d))) => index(a) <= index(c) && index(d) <= index(b)
    }
    within(rows, that.rows)(identity) && within(columns, that.columns)(_.index)

  /**
    * Whether this range and `that` have a cell in common.
    */
  def overlaps(that: CellRange): Boolean =
    def meet[T](x: Option[(T, T)], y: Option[(T, T)])(index: T => Int): Boolean = (x, y) match {
      case (Some((a, b)), Some((c, d))) => index(a) <= index(d) && index(c) <= index(b)
      case _ => true
    }
    meet(rows, that.rows)(identity) && meet(columns, that.columns)(_.index)

  /**
    * The columns this range takes in full, if it is whole columns.
    */
  def wholeColumns: Option[Seq[Column]] = (rows, columns) match {
    case (None, Some((a, b))) => Some((a.index to b.index).map(Column(_)))
    case _ => None
  }

  /**
    * The first and last row this range takes in full, if it is whole rows.
    */
  def wholeRows: Option[(Int, Int)] = (rows, columns) match {
    case (Some(rs), None) => Some(rs)
    case _ => None
  }

  /**
    * The range as a spreadsheet writes it: "B3", "A1:C5", "B:D" or "3:5".
    */
  def name: String = (rows, columns) match {
    case (Some((r1, r2)), Some((c1, c2))) =>
      if r1 == r2 && c1 == c2 then s"${c1.name}$r1" else s"${c1.name}$r1:${c2.name}$r2"
    case (None, Some((c1, c2))) => s"${c1.name}:${c2.name}"
    case (Some((r1, r2)), None) => s"$r1:$r2"
    case (None, None) => "A:ZZ"
  }

  override def toString: String = name

object CellRange:
  /**
    * The one cell `ref`.
    */
  def cell(ref: CellRef): CellRange = block(ref, ref)

  /**
    * The block with corners `a` and `b`, in any order.
    */
  def block(a: CellRef, b: CellRef): CellRange =
    CellRange(Some(ordered(a.row, b.row)), Some(orderedColumns(a.column, b.column)))

  /**
    * Whole columns, from `a` to `b` in any order.
    */
  def columns(a: Column, b: Column): CellRange = CellRange(None, Some(orderedColumns(a, b)))

  /**
    * Whole rows, from `a` to `b` in any order.
    */
  def rows(a: Int, b: Int): CellRange =
    require(a >= 1 && b >= 1, s"row out of range: ${a min b}")
    CellRange(Some(ordered(a, b)), None)

  private val rowRange = """([1-9][0-9]*):([1-9][0-9]*)""".r
  private val columnRange = """([A-Z]{1,2}):([A-Z]{1,2})""".r
  private val blockRange = """([A-Z]{1,2}[1-9][0-9]*):([A-Z]{1,2}[1-9][0-9]*)""".r

  /**
    * Decode a range such as "B3", "A1:C5", "B:D" or "3:5", or `None` if it is not one.
    */
  def parse(s: String): Option[CellRange] = s.trim.toUpperCase match {
    case blockRange(a, b) => for x <- CellRef.parse(a); y <- CellRef.parse(b) yield block(x, y)
    case columnRange(a, b) => for x <- Column.parse(a); y <- Column.parse(b) yield columns(x, y)
    case rowRange(a, b) => for x <- a.toIntOption; y <- b.toIntOption yield rows(x, y)
    case t => CellRef.parse(t).map(cell)
  }

  /**
    * Decode a range such as "B3", "A1:C5", "B:D" or "3:5".
    *
    * @throws IllegalArgumentException if `s` is not a valid range.
    */
  def apply(s: String): CellRange = parse(s).getOrElse(throw IllegalArgumentException(s"invalid range: '$s'"))

  /**
    * A range is written in JSON as its name.
    */
  given JsonCodec[CellRange] = JsonCodec.string.transformOrFail(s => parse(s).toRight(s"invalid range: '$s'"), _.name)

  private def ordered(a: Int, b: Int): (Int, Int) = (a min b, a max b)

  private def orderedColumns(a: Column, b: Column): (Column, Column) = if a.index <= b.index then (a, b) else (b, a)
