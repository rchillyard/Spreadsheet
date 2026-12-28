package com.phasmidsoftware.spreadsheet

/**
  * A spreadsheet column, decoded once from its name when it is created.
  *
  * Columns are numbered from 1, as in a spreadsheet: A..Z are 1..26, AA..AZ are 27..52, ..., ZZ is 702.
  * Two `Column`s for the same column are equal and hash alike, so they are safe to use as map keys.
  *
  * @param index the column number, in range `1 .. Column.size`.
  */
final case class Column private (index: Int):
  /**
    * The column's name, e.g. "A" for 1 or "AA" for 27.
    */
  def name: String =
    if index <= 26 then Column.letter(index - 1).toString
    else s"${Column.letter((index - 1) / 26 - 1)}${Column.letter((index - 1) % 26)}"

  override def toString: String = name

object Column:
  private val letters = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
  private val regex = "([A-Z])([A-Z])?".r

  /**
    * The number of columns supported: A..Z and AA..ZZ.
    */
  val size: Int = 26 * 27

  /**
    * Decode a column name such as "A" or "AB".
    *
    * @param name one or two upper-case letters.
    * @throws IllegalArgumentException if `name` is not a valid column name.
    */
  def apply(name: String): Column = name match {
    case regex(c, null) => new Column(letters.indexOf(c) + 1)
    case regex(c, x) => new Column((letters.indexOf(c) + 1) * 26 + letters.indexOf(x) + 1)
    case _ => throw IllegalArgumentException(s"invalid column name: '$name'")
  }

  /**
    * Decode a column name such as "A" or "AB", or `None` if it is not a valid column name.
    */
  def parse(name: String): Option[Column] = Option.when(regex.matches(name))(apply(name))

  /**
    * The column with the given number.
    *
    * @param index the column number, in range `1 .. size`.
    * @throws IllegalArgumentException if `index` is out of range.
    */
  def apply(index: Int): Column =
    require(index >= 1 && index <= size, s"column index out of range: $index")
    new Column(index)

  given Ordering[Column] = Ordering.by(_.index)

  private def letter(i: Int): Char = letters(i)
