package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Angle, Eager, RationalNumber, Real, WholeNumber}
import com.phasmidsoftware.number.core.inner.{Notation, Rational, RationalStyle}

/**
  * How a cell's value is shown, given its format and its column's width.
  *
  * Number offers two ways to render a value, and they don't combine: `renderInStyle` chooses how a
  * fraction is written, and `render(width, decimal)` fits a value into a number of characters, showing
  * `###` where it can't. So a cell is rendered in its style first, and if that doesn't fit its column,
  * with `render(width, decimal)`, which uses Number's default style.
  *
  * A value shown in a unit is converted to it, then shown in the same way, followed by the unit's symbol.
  * A value that has units of its own, from its formula, is shown with their symbol in the same way.
  * Number has its own forms for these units, a percentage `RationalNumber` and an `Angle` in degrees,
  * but `render(width, true)` ignores them (an angle of 90° is `1.570796326794897≈`), so they aren't used.
  */
object Display:
  /**
    * The width a decimal is given in a column that has no width of its own: enough for a `Double`.
    */
  val decimalWidth: Int = 20

  /**
    * A value as a cell shows it.
    *
    * @param text what the cell shows.
    * @param unit the unit it is shown in: the format's, or, if the format sets none or one that can't
    *             apply to the value, the value's own.
    * @param note why it isn't shown in the format's unit, if it can't be.
    * @param inNote why it isn't shown in the units of the format's `in`, if it can't be.
    */
  final case class Shown(text: String, unit: DisplayUnit = DisplayUnit.Plain, note: Option[String] = None, inNote: Option[String] = None)

  /**
    * The value `v` as a cell with format `format` shows it, in at most `width` characters if a width is given.
    */
  def apply(v: Eager, format: Format, width: Option[Int]): String = shown(v, format, width).text

  /**
    * The value `m` as a cell with format `format` shows it, in at most `width` characters if a width is given.
    */
  def apply(m: Measure, format: Format, width: Option[Int]): String = shown(m, format, width).text

  /**
    * The value `m` as a cell with format `format` shows it, in at most `width` characters if a width is
    * given, and why it isn't shown in the format's unit, if it can't be.
    *
    * A value with units, such as 67.65(41) m, is shown as its number in the format's style, then its units'
    * symbol: in the units the format's `in` gives, if it gives some that the value converts to, and otherwise
    * in its own. The format's unit (percent, radians or degrees) applies only to a pure number.
    */
  def shown(m: Measure, format: Format, width: Option[Int]): Shown = present(m, format, width)._1

  /**
    * The pure number `v` as a cell with format `format` shows it, in at most `width` characters if a width is
    * given, and why it isn't shown in the format's unit, if it can't be.
    */
  def shown(v: Eager, format: Format, width: Option[Int]): Shown = present(v, format, width)._1

  /**
    * The number that a cell with format `format` shows for the value `m`, before it is written: in the unit or
    * units it is shown in, so 90 for ½𝛑 shown in degrees, 25 for ¼ as a percentage, and 200 for 2 m shown in cm.
    */
  def number(m: Measure, format: Format): Eager = present(m, format, None)._2

  // The value `m` as it is shown, and the number shown.
  private def present(m: Measure, format: Format, width: Option[Int]): (Shown, Eager) =
    val in = format.in.filter(_.nonEmpty)
    if m.isPure then
      val (shown, number) = present(m.number, format, width)
      (shown.copy(inNote = in.map(u => s"set to show in $u, but it has no units")), number)
    else
      val (converted, inNote) = in.fold((m, None)) { u =>
        m.in(u).fold(why => (m, Some(s"set to show in $u, but $why")), (_, None))
      }
      val text = withSymbol(converted.number, s" ${converted.symbol}", format, width)
      val note = format.unit.filterNot(_ == DisplayUnit.Plain).map(unit => s"set to ${name(unit)}, but it is in ${m.symbol}")
      (Shown(text, note = note, inNote = inNote), converted.number)

  // The pure number `v` as it is shown, and the number shown.
  private def present(v: Eager, format: Format, width: Option[Int]): (Shown, Eager) =
    val unit = format.unit.getOrElse(DisplayUnit.Plain)
    // The value in its own unit, as the format's can't apply to it, and why.
    def as(reason: String) = (Shown(plain(v, format, width), ownUnit(v), Some(s"set to ${name(unit)}, but $reason")), v)
    (unit, v) match {
      case (DisplayUnit.Plain, _) => (Shown(plain(v, format, width), ownUnit(v)), v)
      case (DisplayUnit.Percent, n: (WholeNumber | RationalNumber | Real)) =>
        // A percentage is always a decimal: 33.<3>%, never 100/3%.
        val decimal = format.copy(decimal = Some(true))
        val p = hundredfold(n)
        if plain(p, decimal, width).contains('%') then as("its uncertainty is already a percentage")
        else (Shown(withSymbol(p, unit.symbol, decimal, width), unit), p)
      case (DisplayUnit.Percent, _) => as("not a pure number")
      case (DisplayUnit.Radians, a: Angle) => (Shown(plain(radians(a), format, width), unit), radians(a))
      case (DisplayUnit.Degrees, a: Angle) =>
        val d = degrees(a)
        (Shown(withSymbol(d, unit.symbol, format, width), unit), d)
      case (_, _) => as("not an angle")
    }

  // A unit as a note names it.
  private def name(unit: DisplayUnit): String = unit match {
    case DisplayUnit.Plain => "none"
    case DisplayUnit.Percent => "percent"
    case DisplayUnit.Radians => "radians"
    case DisplayUnit.Degrees => "degrees"
  }

  /**
    * The unit `v` is shown in when its format sets none: an angle's, radians unless it is in degrees,
    * and otherwise none.
    */
  def ownUnit(v: Eager): DisplayUnit = v match {
    case a: Angle => if a.degrees then DisplayUnit.Degrees else DisplayUnit.Radians
    case _ => DisplayUnit.Plain
  }

  /**
    * The angle `a` in radians: as a multiple of 𝛑, as Number writes an angle that isn't in degrees.
    */
  def radians(a: Angle): Eager = if a.degrees then Angle(a.number) else a

  /**
    * The angle `a` as a number of degrees.
    */
  def degrees(a: Angle): Eager = a.number * RationalNumber(Rational(180))

  /**
    * The pure number `n` times 100, exactly where `n` is exact: 100 × ⅓ is 100/3.
    */
  def hundredfold(n: WholeNumber | RationalNumber | Real): Eager = n * RationalNumber(Rational(100))

  // The value `v` followed by `symbol`, in at most `width` characters in all.
  private def withSymbol(v: Eager, symbol: String, format: Format, width: Option[Int]): String =
    width match {
      case Some(w) if w <= length(symbol) => "#" * w
      case _ =>
        val text = plain(v, format, width.map(_ - length(symbol)))
        if text.nonEmpty && text.forall(_ == '#') then text + "#" * length(symbol) else text + symbol
    }

  /**
    * The value `v` as a cell with format `format` shows it, ignoring the format's unit.
    *
    * A value with no decimal, such as i, is shown as it is written, where that fits.
    */
  def plain(v: Eager, format: Format, width: Option[Int]): String =
    if format.decimal.contains(true) then
      val w = width.getOrElse(decimalWidth)
      val decimal = v.render(w, true)
      if decimal.forall(_ == '#') then v.render(w, false) else decimal
    else
      val styled = inStyle(v, format)
      width match {
        case Some(w) if length(styled) > w => v.render(w, false)
        case _ => styled
      }

  /**
    * The value `v` with the fraction style and glyphs of `format`, or as Number renders it if `format`
    * sets neither.
    */
  def inStyle(v: Eager, format: Format): String =
    if format.style.isEmpty && format.vulgar.isEmpty then v.render
    else v.renderInStyle(rationalStyle(format.style.getOrElse(FractionStyle.Auto)), format.vulgar.getOrElse(Notation.useVulgarFractions))

  /**
    * Number's style for a fraction style.
    */
  def rationalStyle(style: FractionStyle): RationalStyle = style match {
    case FractionStyle.Auto => RationalStyle.Auto
    case FractionStyle.Fraction => RationalStyle.Fraction
    case FractionStyle.Decimal => RationalStyle.Decimal
  }

  // Characters, not UTF-16 units, as Number counts a width: 𝛑 is one character.
  private def length(s: String): Int = s.codePointCount(0, s.length)
