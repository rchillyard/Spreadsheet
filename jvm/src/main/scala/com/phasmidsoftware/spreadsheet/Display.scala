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
  * A value shown in a unit is converted to it, then shown in the same way, followed by the unit's symbol. A currency
  * is the exception: its symbol comes first, and the amount is rounded to cents, as `$1234.50`.
  *
  * With commas set, the digits of each whole number shown, and of the whole part of each decimal, are grouped in
  * threes: `18,446,744,073,709,551,617`, `$1,234.50`. A value that doesn't fit its column with commas is shown without.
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
      case (currency, n: (WholeNumber | RationalNumber | Real)) if currency.isCurrency =>
        val (amount, text) = money(n, currency, format.commas.contains(true))
        width match {
          case Some(w) if length(text) > w =>
            val plainText = money(n, currency, false)._2
            (Shown(if length(plainText) <= w then plainText else "#" * w, unit), amount)
          case _ => (Shown(text, unit), amount)
        }
      case (currency, _) if currency.isCurrency => as("not a real number")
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
    case DisplayUnit.Dollars => "dollars"
    case DisplayUnit.Pounds => "pounds"
    case DisplayUnit.Euros => "euros"
  }

  /**
    * The real number `n` as an amount of money: rounded to cents, half a cent away from zero, and written with
    * the currency's symbol first and two decimal places, as `$1234.50` or `-£0.33`; with commas, `$1,234.50`.
    *
    * @return the amount, as the exact number of cents over 100, and how it is written.
    */
  def money(n: WholeNumber | RationalNumber | Real, currency: DisplayUnit, commas: Boolean): (Eager, String) =
    val r = n match {
      case w: WholeNumber => Rational(w.x)
      case q: RationalNumber => q.r
      case x: Real => x.value
    }
    // The nearest whole number of cents, rounding half a cent away from zero.
    val hundredfold = r * Rational(100)
    val cents = (hundredfold.n.abs * 2 + hundredfold.d) / (hundredfold.d * 2)
    val negative = r.signum < 0 && cents != 0
    val whole = (cents / 100).toString
    val text = s"${if negative then "-" else ""}${currency.symbol}${if commas then group(whole) else whole}.${f"${(cents % 100).toInt}%02d"}"
    (RationalNumber(Rational(if negative then -cents else cents, 100)), text)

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
    val text = ungrouped(v, format, width)
    if !format.commas.contains(true) then text
    else
      val withCommas = grouped(text)
      if width.forall(length(withCommas) <= _) then withCommas
      else text

  // The value `v` as `plain` shows it, without commas.
  private def ungrouped(v: Eager, format: Format, width: Option[Int]): String =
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

  /**
    * `text` with the digits of each whole number in it, and of the whole part of each decimal, grouped in threes
    * with commas: `18446744073709551617` is `18,446,744,073,709,551,617`, `1234.5` is `1,234.5` and `-12345/7` is
    * `-12,345/7`. Digits after a decimal point, in brackets, as in `3.<142857>` or `67.65(41)`, or in an exponent,
    * as in `1.8*E+19`, are left as they are.
    */
  def grouped(text: String): String =
    val b = new StringBuilder
    var i = 0
    while i < text.length do
      if text.charAt(i).isDigit then
        val end = text.indexWhere(c => !c.isDigit, i) match { case -1 => text.length; case j => j }
        val digits = text.substring(i, end)
        b.append(if startsWhole(text, i) then group(digits) else digits)
        i = end
      else
        b.append(text.charAt(i))
        i += 1
    b.toString

  // Whether the digits starting at `i` in `text` are a whole number, or the whole part of a decimal: not after a
  // decimal point, an opening bracket or an exponent's E and sign.
  private def startsWhole(text: String, i: Int): Boolean =
    val before = if i > 0 then Some(text.charAt(i - 1)) else None
    val twoBefore = if i > 1 then Some(text.charAt(i - 2)) else None
    before match {
      case Some('.' | '<' | '(' | '[' | 'E' | 'e') => false
      case Some('+' | '-') => !twoBefore.exists(c => c == 'E' || c == 'e')
      case _ => true
    }

  // A run of digits grouped in threes from the right: "1234567" is "1,234,567".
  private def group(digits: String): String = digits.reverse.grouped(3).mkString(",").reverse

  // Characters, not UTF-16 units, as Number counts a width: 𝛑 is one character.
  private def length(s: String): Int = s.codePointCount(0, s.length)
