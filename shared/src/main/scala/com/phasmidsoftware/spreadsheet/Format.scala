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
  * The family of font a cell is drawn in. A number in a column with a width is always drawn in the monospaced font,
  * whatever its format's font, since the column's width is a number of that font's characters.
  */
enum FontFamily:
  /**
    * The ordinary font of the page, without serifs. The default.
    */
  case Sans

  /**
    * A font with serifs.
    */
  case Serif

  /**
    * A monospaced font, whose characters are all one width.
    */
  case Mono

object FontFamily:
  /**
    * A font family is written in JSON as its name in lower case.
    */
  given JsonCodec[FontFamily] = JsonCodec.string.transformOrFail(
    s => values.find(_.toString.equalsIgnoreCase(s)).toRight(s"invalid font: '$s'"),
    _.toString.toLowerCase
  )

/**
  * The unit a value is shown in. It changes how the value is shown, not the value: a formula that refers
  * to a cell shown in degrees sees the same angle as before.
  *
  * These units are for pure numbers and angles. A quantity, a value with units of its own such as `9.81 m/s²`,
  * is shown in those, or in the units its format's `in` gives.
  *
  * @param symbol how the unit is written with a value, and in JSON: after it, or, for a currency, before it.
  */
enum DisplayUnit(val symbol: String):
  /**
    * No unit: the value as Number gives it. An angle is a multiple of 𝛑 (`½𝛑`), which is radians.
    */
  case Plain extends DisplayUnit("")

  /**
    * Hundredths, of a pure number (whole, rational or real), always as a decimal: ⅓ is `33.<3>%`.
    */
  case Percent extends DisplayUnit("%")

  /**
    * An angle in radians: `½𝛑`, or `1.570796326794897≈` as a decimal.
    */
  case Radians extends DisplayUnit("rad")

  /**
    * An angle in degrees: ½𝛑 is `90°`.
    */
  case Degrees extends DisplayUnit("°")

  /**
    * An amount of money in US dollars: a real number, rounded to cents, after the symbol: `$1234.50`.
    */
  case Dollars extends DisplayUnit("$")

  /**
    * An amount of money in pounds sterling: `£1234.50`.
    */
  case Pounds extends DisplayUnit("£")

  /**
    * An amount of money in euros: `€1234.50`.
    */
  case Euros extends DisplayUnit("€")

  /**
    * Whether this unit is a currency, written before the value, which is rounded to cents.
    */
  def isCurrency: Boolean = this == Dollars || this == Pounds || this == Euros

object DisplayUnit:
  /**
    * A unit is written in JSON as its symbol, so that units Number reads later can be written the same
    * way. No unit is written as "none".
    */
  given JsonCodec[DisplayUnit] = JsonCodec.string.transformOrFail(
    s => if s == "none" then Right(Plain) else values.find(u => u != Plain && u.symbol == s).toRight(s"invalid unit: '$s'"),
    u => if u == Plain then "none" else u.symbol
  )

/**
  * How a cell that holds a sequence, such as the primes, shows it (rchillyard/Spreadsheet#2).
  */
enum Spill:
  /**
    * In the cell itself, as its first terms: `2, 3, 5, 7, …`.
    */
  case Summary

  /**
    * One term to a cell, the first in the cell itself and the rest in the `n - 1` cells below it.
    */
  case Down(n: Int)

  /**
    * One term to a cell, the first in the cell itself and the rest in the `n - 1` cells to its right.
    */
  case Right(n: Int)

  /**
    * How many cells the sequence takes, if it spills: the count of terms shown.
    */
  def count: Option[Int] = this match {
    case Summary => None
    case Down(n) => Some(n)
    case Right(n) => Some(n)
  }

  /**
    * The offset, in rows and columns, of the cell holding term `i` (from 0) from the cell holding the sequence.
    */
  def offset(i: Int): (Int, Int) = this match {
    case Right(_) => (0, i)
    case _ => (i, 0)
  }

object Spill:
  /**
    * The most terms a sequence may spill.
    */
  val maxCount: Int = 100

  /**
    * A spill is written in JSON as "none", or as its direction and count: "down 10", "right 5".
    */
  given JsonCodec[Spill] = JsonCodec.string.transformOrFail(
    s =>
      def counted(n: String)(f: Int => Spill) = n.toIntOption.filter(n => n >= 1 && n <= maxCount).map(f).toRight(s"spill count must be 1 to $maxCount: '$s'")
      s.trim.split("\\s+").toList match {
        case List("none") => scala.util.Right(Summary)
        case List("down", n) => counted(n)(Down(_))
        case List("right", n) => counted(n)(Right(_))
        case _ => Left(s"invalid spill: '$s'")
      },
    {
      case Summary => "none"
      case Down(n) => s"down $n"
      case Right(n) => s"right $n"
    }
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
  * @param unit    the unit the value is shown in.
  * @param spill   how a sequence is shown: as a summary in its cell, or one term to a cell, down or to the right.
  * @param commas  whether the digits of a whole number, or of the whole part of a decimal, are grouped in threes with
  *                commas: `18,446,744,073,709,551,617`, `1,234.5`.
  * @param font    the family of font the cell is drawn in. Like bold and italic, it changes how the cell is drawn,
  *                not what it shows.
  * @param bold    whether the cell is drawn in bold.
  * @param italic  whether the cell is drawn in italic.
  * @param in      the units a quantity is shown in, as Number's units grammar writes them (`ft/s²`), converted to
  *                them from its own; empty for its own units. Like `unit`, it changes how the value is shown, not
  *                the value. Units that Number can't read, or that measure something else, are noted on the cell.
  */
final case class Format(decimal: Option[Boolean] = None, style: Option[FractionStyle] = None, vulgar: Option[Boolean] = None, unit: Option[DisplayUnit] = None, spill: Option[Spill] = None, in: Option[String] = None, commas: Option[Boolean] = None,
                        font: Option[FontFamily] = None, bold: Option[Boolean] = None, italic: Option[Boolean] = None):

  /**
    * This format, with any setting it leaves unset taken from `under`.
    */
  def over(under: Format): Format =
    Format(decimal.orElse(under.decimal), style.orElse(under.style), vulgar.orElse(under.vulgar), unit.orElse(under.unit), spill.orElse(under.spill), in.orElse(under.in),
      commas.orElse(under.commas), font.orElse(under.font), bold.orElse(under.bold), italic.orElse(under.italic))

  /**
    * Whether this format sets every setting that `that` sets, so that `that` makes no difference under it.
    */
  def hides(that: Format): Boolean =
    (that.decimal.isEmpty || decimal.isDefined) && (that.style.isEmpty || style.isDefined) &&
      (that.vulgar.isEmpty || vulgar.isDefined) && (that.unit.isEmpty || unit.isDefined) && (that.spill.isEmpty || spill.isDefined) &&
      (that.in.isEmpty || in.isDefined) && (that.commas.isEmpty || commas.isDefined) &&
      (that.font.isEmpty || font.isDefined) && (that.bold.isEmpty || bold.isDefined) && (that.italic.isEmpty || italic.isDefined)

  /**
    * Whether this format sets nothing.
    */
  def isEmpty: Boolean = this == Format.empty

object Format:
  val empty: Format = Format()

  /**
    * Every setting at Number's default: the format a cell has when nothing has been applied to it.
    */
  val default: Format = Format(Some(false), Some(FractionStyle.Auto), Some(true), Some(DisplayUnit.Plain), Some(Spill.Summary), Some(""), Some(false),
    Some(FontFamily.Sans), Some(false), Some(false))

  // The units a quantity is shown in are trimmed, so that " ft " and "ft" are one setting.
  given JsonCodec[Format] = DeriveJsonCodec.gen[Format].transform(f => f.copy(in = f.in.map(_.trim)), identity)

/**
  * A format applied to a range.
  */
final case class FormatRule(range: CellRange, format: Format)

object FormatRule:
  given JsonCodec[FormatRule] = DeriveJsonCodec.gen

/**
  * A sheet's header rows and columns: the first `rows` rows and the first `columns` columns, which stay in view
  * while the rest of the grid scrolls under them, as a spreadsheet's frozen panes do.
  */
final case class SheetHeaders(rows: Int, columns: Int):

  /**
    * Why these can't be a sheet's headers, if they can't: each must be `0 .. SheetHeaders.max`.
    */
  def problem: Option[String] =
    Option.when(rows < 0 || rows > SheetHeaders.max || columns < 0 || columns > SheetHeaders.max)(
      s"header rows and columns must be 0 to ${SheetHeaders.max}: $rows, $columns")

  /**
    * Whether the sheet has no header rows or columns.
    */
  def isEmpty: Boolean = rows == 0 && columns == 0

object SheetHeaders:
  val none: SheetHeaders = SheetHeaders(0, 0)

  /**
    * The most header rows, or header columns, a sheet may have.
    */
  val max: Int = 20

  given JsonCodec[SheetHeaders] = DeriveJsonCodec.gen[SheetHeaders].transformOrFail(h => h.problem.toLeft(h), identity)

/**
  * How a sheet is laid out: the formats applied to its cells, the widths fixed for its columns, and its
  * header rows and columns.
  *
  * Formats are applied to ranges in turn, as they are in other spreadsheets: each setting of a cell
  * comes from the last rule that covers the cell and sets it. So that formatting the same cells over and
  * over doesn't pile up rules, a format applied to the range of the last rule is merged into it, and a
  * rule that a later one hides entirely is dropped.
  *
  * @param rules   the formats, in the order they were applied.
  * @param widths  the width of each column that has one, in characters.
  * @param headers the rows and columns that stay in view while the rest of the grid scrolls.
  */
final case class Formatting(rules: List[FormatRule], widths: Map[Column, Int], headers: SheetHeaders = SheetHeaders.none):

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
    * This formatting with `headers` as its header rows and columns.
    *
    * @throws IllegalArgumentException if either is not in range `0 .. SheetHeaders.max`.
    */
  def withHeaders(headers: SheetHeaders): Formatting =
    headers.problem.foreach(p => throw IllegalArgumentException(p))
    copy(headers = headers)

  /**
    * Whether nothing has been formatted.
    */
  def isEmpty: Boolean = rules.isEmpty && widths.isEmpty && headers.isEmpty

object Formatting:
  val empty: Formatting = Formatting(Nil, Map.empty)

  /**
    * The widest a column may be set, in characters.
    */
  val maxWidth: Int = 100

  // In JSON, a column's width is keyed by its name: {"B": 12}. A sheet with no headers leaves them out.
  private final case class Surrogate(rules: List[FormatRule], widths: Map[String, Int], headers: Option[SheetHeaders] = None)

  private given JsonCodec[Surrogate] = DeriveJsonCodec.gen

  given JsonCodec[Formatting] = summon[JsonCodec[Surrogate]].transformOrFail(
    s =>
      val columns = s.widths.toList.map { (name, w) =>
        if w < 1 || w > maxWidth then Left(s"column width must be 1 to $maxWidth: $w")
        else Column.parse(name).map(_ -> w).toRight(s"invalid column name: '$name'")
      }
      columns.collectFirst { case Left(e) => e }
        .toLeft(Formatting(s.rules, columns.collect { case Right(cw) => cw }.toMap, s.headers.getOrElse(SheetHeaders.none))),
    f => Surrogate(f.rules, f.widths.map((c, w) => c.name -> w), Option.unless(f.headers.isEmpty)(f.headers))
  )
