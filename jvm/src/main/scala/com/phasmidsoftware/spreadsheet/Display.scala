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
    * @param unit the unit it is shown in: the format's, or, if the format sets none, the value's own.
    * @param note why it isn't shown in the format's unit, if it can't be.
    */
  final case class Shown(text: String, unit: DisplayUnit = DisplayUnit.Plain, note: Option[String] = None)

  /**
    * The value `v` as a cell with format `format` shows it, in at most `width` characters if a width is given.
    */
  def apply(v: Eager, format: Format, width: Option[Int]): String = shown(v, format, width).text

  /**
    * The value `v` as a cell with format `format` shows it, in at most `width` characters if a width is
    * given, and why it isn't shown in the format's unit, if it can't be.
    */
  def shown(v: Eager, format: Format, width: Option[Int]): Shown =
    val unit = format.unit.getOrElse(DisplayUnit.Plain)
    def as(note: String) = Shown(plain(v, format, width), unit, Some(note))
    (unit, v) match {
      case (DisplayUnit.Plain, _) => Shown(plain(v, format, width), ownUnit(v))
      case (DisplayUnit.Percent, n: (WholeNumber | RationalNumber | Real)) =>
        // A percentage is always a decimal: 33.<3>%, never 100/3%.
        val decimal = format.copy(decimal = Some(true))
        val p = hundredfold(n)
        if plain(p, decimal, width).contains('%') then as("its uncertainty is already shown as a percentage, so it isn't shown as one")
        else Shown(withSymbol(p, unit.symbol, decimal, width), unit)
      case (DisplayUnit.Percent, _) => as("not a pure number, so not shown as a percentage")
      case (DisplayUnit.Radians, a: Angle) => Shown(plain(radians(a), format, width), unit)
      case (DisplayUnit.Degrees, a: Angle) => Shown(withSymbol(degrees(a), unit.symbol, format, width), unit)
      case (_, _) => as("not an angle, so not shown in radians or degrees")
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
