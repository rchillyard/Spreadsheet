package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber}
import com.phasmidsoftware.number.core.inner.{Notation, RationalStyle}

/**
  * How a cell's value is shown, given its format and its column's width.
  *
  * Number offers two ways to render a value, and they don't combine: `renderInStyle` chooses how a
  * fraction is written, and `render(width, decimal)` fits a value into a number of characters, showing
  * `###` where it can't. So a cell is rendered in its style first, and if that doesn't fit its column,
  * with `render(width, decimal)`, which uses Number's default style.
  */
object Display:
  /**
    * The width a decimal is given in a column that has no width of its own: enough for a `Double`.
    */
  val decimalWidth: Int = 20

  /**
    * The value `v` as a cell with format `format` shows it, in at most `width` characters if a width is given.
    *
    * A value with no decimal, such as i, is shown as it is written, where that fits.
    */
  def apply(v: Eager, format: Format, width: Option[Int]): String =
    if format.decimal.contains(true) then
      val w = width.getOrElse(decimalWidth)
      exactDecimal(v, w).getOrElse {
        val decimal = v.render(w, true)
        if decimal.forall(_ == '#') then v.render(w, false) else decimal
      }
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
    * A rational value `v` as an exact decimal, its repeating digits in angle brackets (22/7 is
    * `3.<142857>`), if that fits in `width` characters.
    *
    * TEMPORARY: `render(width, true)` gives 22/7 as `3.142857142857143≈`, though the value is exact,
    * so this asks Number for the decimal style itself. When Number's `render(width, true)` uses the
    * repeating form where it fits (Number#1079), remove this.
    */
  def exactDecimal(v: Eager, width: Int): Option[String] = v match {
    case r: RationalNumber =>
      val decimal = r.renderInStyle(RationalStyle.Decimal, false, width, width)
      Option.when(!decimal.contains('/') && length(decimal) <= width)(decimal)
    case _ => None
  }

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
