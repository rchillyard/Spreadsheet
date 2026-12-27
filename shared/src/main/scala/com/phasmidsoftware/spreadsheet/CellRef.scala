package com.phasmidsoftware.spreadsheet

/**
  * A reference to one cell, such as `A1` or `AB12`: a column followed by a row number, both counted from 1.
  *
  * @param row    the row number, at least 1.
  * @param column the column.
  */
final case class CellRef(row: Int, column: Column):
  require(row >= 1, s"row out of range: $row")

  /**
    * The cell's name, e.g. "A1".
    */
  def name: String = s"${column.name}$row"

  override def toString: String = name

object CellRef:
  private val regex = "([A-Z]{1,2})([1-9][0-9]*)".r

  /**
    * Decode a cell name such as "A1" or "AB12".
    *
    * @throws IllegalArgumentException if `name` is not a valid cell name.
    */
  def apply(name: String): CellRef = parse(name).getOrElse(throw IllegalArgumentException(s"invalid cell name: '$name'"))

  /**
    * Decode a cell name such as "A1" or "AB12", or `None` if it is not a valid cell name.
    */
  def parse(name: String): Option[CellRef] = name match {
    case regex(c, r) => r.toIntOption.map(CellRef(_, Column(c)))
    case _ => None
  }

  given Ordering[CellRef] = Ordering.by(c => (c.row, c.column.index))
