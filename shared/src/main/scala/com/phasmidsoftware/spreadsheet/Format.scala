package com.phasmidsoftware.spreadsheet

import zio.json.{DeriveJsonCodec, JsonCodec}

/**
  * How a fraction that is not a whole number is written, as Number's `RationalStyle` has it.
  */
enum FractionStyle:
  /**
    * A terminating decimal (0.125) where there is one, a short fraction (22/7) where there isn't,
    * otherwise a repeating decimal (0.<3>). Number's default.
    */
  case Auto

  /**
    * Always a fraction: 3/2, 1/8.
    */
  case Fraction

  /**
    * A decimal wherever there is one, terminating (1.5) or repeating (3.<142857>).
    */
  case Decimal

object FractionStyle:
  /**
    * A style is written in JSON as its name in lower case.
    */
  given JsonCodec[FractionStyle] = JsonCodec.string.transformOrFail(
    s => values.find(_.toString.equalsIgnoreCase(s)).toRight(s"invalid fraction style: '$s'"),
    _.toString.toLowerCase
  )

/**
  * How the value in a cell is shown. Each setting is optional: one left unset is taken from the formats
  * applied before, and in the end from Number's own rendering.
  *
  * @param decimal true for a decimal, as a table of numbers wants (`0.333*`, `1.571*`); false for Number's
  *                exact rendering (`⅓`, `½𝛑`), which is the default.
  * @param style   how a fraction is written.
  * @param vulgar  whether a fraction with a glyph of its own is written with it: `⅓` rather than `1/3`.
  *                NOTE Number uses the glyph in every style, so turn this off to see 1/3 as 0.<3>.
  */
final case class Format(decimal: Option[Boolean] = None, style: Option[FractionStyle] = None, vulgar: Option[Boolean] = None):

  /**
    * This format, with any setting it leaves unset taken from `under`.
    */
  def over(under: Format): Format = Format(decimal.orElse(under.decimal), style.orElse(under.style), vulgar.orElse(under.vulgar))

  /**
    * Whether this format sets every setting that `that` sets, so that `that` makes no difference under it.
    */
  def hides(that: Format): Boolean =
    (that.decimal.isEmpty || decimal.isDefined) && (that.style.isEmpty || style.isDefined) && (that.vulgar.isEmpty || vulgar.isDefined)

  /**
    * Whether this format sets nothing.
    */
  def isEmpty: Boolean = this == Format.empty

object Format:
  val empty: Format = Format()

  /**
    * Every setting at Number's default: the format a cell has when nothing has been applied to it.
    */
  val default: Format = Format(Some(false), Some(FractionStyle.Auto), Some(true))

  given JsonCodec[Format] = DeriveJsonCodec.gen

/**
  * A format applied to a range.
  */
final case class FormatRule(range: CellRange, format: Format)

object FormatRule:
  given JsonCodec[FormatRule] = DeriveJsonCodec.gen

/**
  * How a sheet is laid out: the formats applied to its cells, and the widths fixed for its columns.
  *
  * Formats are applied to ranges in turn, as they are in other spreadsheets: each setting of a cell
  * comes from the last rule that covers the cell and sets it. So that formatting the same cells over and
  * over doesn't pile up rules, a format applied to the range of the last rule is merged into it, and a
  * rule that a later one hides entirely is dropped.
  *
  * @param rules  the formats, in the order they were applied.
  * @param widths the width of each column that has one, in characters.
  */
final case class Formatting(rules: List[FormatRule], widths: Map[Column, Int]):

  /**
    * The format of the cell `ref`: every setting the rules give it, the later rules first.
    */
  def formatOf(ref: CellRef): Format = rules.foldLeft(Format.empty)((f, r) => if r.range.contains(ref) then r.format.over(f) else f)

  /**
    * The width of `column`, if it has one.
    */
  def widthOf(column: Column): Option[Int] = widths.get(column)

  /**
    * This formatting with `format` applied to `range`.
    */
  def applied(range: CellRange, format: Format): Formatting =
    if format.isEmpty then this
    else
      // NOTE only the last rule is merged into: an earlier one with the same range can be under a later
      // rule that overlaps it, and moving its settings to the end would put them on top of that rule.
      val (earlier, merged) = rules.lastOption match {
        case Some(FormatRule(`range`, f)) => (rules.init, format.over(f))
        case _ => (rules, format)
      }
      copy(rules = earlier.filterNot(r => range.covers(r.range) && merged.hides(r.format)) :+ FormatRule(range, merged))

  /**
    * This formatting with the formats of `range` cleared, back to the default.
    */
  def cleared(range: CellRange): Formatting =
    val kept = rules.filterNot(r => range.covers(r.range))
    copy(rules = if kept.exists(_.range.overlaps(range)) then kept :+ FormatRule(range, Format.default) else kept)

  /**
    * This formatting with the width of `column` set, or, for `None`, left to fit its contents.
    *
    * @throws IllegalArgumentException if the width is not in range `1 .. Formatting.maxWidth`.
    */
  def withWidth(column: Column, width: Option[Int]): Formatting =
    width.foreach(w => require(w >= 1 && w <= Formatting.maxWidth, s"column width must be 1 to ${Formatting.maxWidth}: $w"))
    copy(widths = width.fold(widths - column)(widths.updated(column, _)))

  /**
    * Whether nothing has been formatted.
    */
  def isEmpty: Boolean = rules.isEmpty && widths.isEmpty

object Formatting:
  val empty: Formatting = Formatting(Nil, Map.empty)

  /**
    * The widest a column may be set, in characters.
    */
  val maxWidth: Int = 100

  // In JSON, a column's width is keyed by its name: {"B": 12}.
  private final case class Surrogate(rules: List[FormatRule], widths: Map[String, Int])

  private given JsonCodec[Surrogate] = DeriveJsonCodec.gen

  given JsonCodec[Formatting] = summon[JsonCodec[Surrogate]].transformOrFail(
    s =>
      val columns = s.widths.toList.map { (name, w) =>
        if w < 1 || w > maxWidth then Left(s"column width must be 1 to $maxWidth: $w")
        else Column.parse(name).map(_ -> w).toRight(s"invalid column name: '$name'")
      }
      columns.collectFirst { case Left(e) => e }.toLeft(Formatting(s.rules, columns.collect { case Right(cw) => cw }.toMap)),
    f => Surrogate(f.rules, f.widths.map((c, w) => c.name -> w))
  )
