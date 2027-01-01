/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.FractionStyle.{Decimal, Fraction}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DisplaySpec extends AnyFlatSpec with Matchers {

  private def show(input: String, format: Format = Format.empty, width: Option[Int] = None): String =
    Display(Sheet.evaluate(input).toOption.get, format, width)

  private def shown(input: String, format: Format = Format.empty, width: Option[Int] = None): Display.Shown =
    Display.shown(Sheet.evaluate(input).toOption.get, format, width)

  private val percent = Format(unit = Some(DisplayUnit.Percent))
  private val degrees = Format(unit = Some(DisplayUnit.Degrees))
  private val radians = Format(unit = Some(DisplayUnit.Radians))
  private val decimals = Format(decimal = Some(true))

  behavior of "Display"

  it should "show a value as Number renders it, with no format" in {
    show("1/3") shouldBe "⅓"
    show("pi/2") shouldBe "½𝛑"
    show("3/2") shouldBe "1.5"
  }
  it should "write fractions in the format's style" in {
    show("3/2", Format(style = Some(Fraction))) shouldBe "3/2"
    show("22/7", Format(style = Some(Decimal))) shouldBe "3.<142857>"
    show("1/3", Format(vulgar = Some(false))) shouldBe "1/3"
    show("pi/2", Format(style = Some(Fraction))) shouldBe "½𝛑"
  }
  it should "show decimals" in {
    show("pi/2", Format(decimal = Some(true)), Some(6)) shouldBe "1.571*"
    show("pi/2", Format(decimal = Some(true))) shouldBe "1.570796326794897≈"
  }
  it should "show a rational as an exact decimal, with its repeating digits, where that fits" in {
    show("22/7", Format(decimal = Some(true))) shouldBe "3.<142857>"
    show("5/12", Format(decimal = Some(true))) shouldBe "0.41<6>"
    show("-22/7", Format(decimal = Some(true))) shouldBe "-3.<142857>"
    show("0.1 + 0.2", Format(decimal = Some(true))) shouldBe "0.3"
    show("1/3", Format(decimal = Some(true)), Some(8)) shouldBe "0.<3>"
  }
  it should "show a rational approximately where its exact decimal doesn't fit" in {
    show("22/7", Format(decimal = Some(true)), Some(8)) shouldBe "3.14286*"
    show("1/97", Format(decimal = Some(true))) shouldBe "0.01030927835051546≈"
  }
  it should "show a value with no decimal as it is written" in {
    show("i", Format(decimal = Some(true))) shouldBe "i"
    show("1 + 2i", Format(decimal = Some(true)), Some(6)) shouldBe "(1+2i)"
    show("1 + 2i", Format(decimal = Some(true)), Some(5)) shouldBe "1+2i"
    show("1 + 2i", Format(decimal = Some(true)), Some(3)) shouldBe "###"
  }
  it should "fit a column's width" in {
    show("1 + sqrt(3)", width = Some(12)) shouldBe "(1 + √3)"
    show("1 + sqrt(3)", width = Some(6)) shouldBe "2.732*"
    show("12345678901", width = Some(6)) shouldBe "######"
  }
  it should "fall back to Number's style where the format's doesn't fit" in {
    show("1/3", Format(style = Some(Decimal), vulgar = Some(false)), Some(4)) shouldBe "⅓"
    show("1/3", Format(style = Some(Decimal), vulgar = Some(false)), Some(5)) shouldBe "0.<3>"
  }
  it should "show a value as a percentage" in {
    show("1/4", percent) shouldBe "25%"
    show("1/8", percent) shouldBe "12.5%"
    show("1/3", percent) shouldBe "33.<3>%"
    show("1/3", percent.over(decimals)) shouldBe "33.<3>%"
    show("1/97", percent) shouldBe "1.0309278350515465≈%"
    show("2", percent) shouldBe "200%"
    show("0.0625", percent) shouldBe "6.25%"
  }
  it should "show an angle in degrees" in {
    show("pi/2", degrees) shouldBe "90°"
    show("pi/6", degrees) shouldBe "30°"
    show("-pi/4", degrees) shouldBe "-45°"
    show("2*pi", degrees) shouldBe "360°"
    show("pi/7", degrees) shouldBe "180/7°"
    show("pi/7", degrees.over(decimals)) shouldBe "25.<714285>°"
  }
  it should "show an angle in radians as Number writes it" in {
    show("pi/2", radians) shouldBe "½𝛑"
    show("pi/2", radians.over(decimals)) shouldBe "1.570796326794897≈"
  }
  it should "fit a value and its unit's symbol in the column's width" in {
    show("1/3", percent.over(decimals), Some(8)) shouldBe "33.<3>%"
    show("2/3", percent.over(decimals), Some(6)) shouldBe "66.7*%"
    show("pi/7", degrees.over(decimals), Some(5)) shouldBe "26.*°"
    show("1/4", percent, Some(1)) shouldBe "#"
  }
  it should "note a value that can't be shown in its unit, and show it without the unit" in {
    shown("2", degrees) shouldBe Display.Shown("2", DisplayUnit.Plain, Some("set to degrees, but not an angle"))
    shown("1/3", radians) shouldBe Display.Shown("⅓", DisplayUnit.Plain, Some("set to radians, but not an angle"))
    val notPure = Some("set to percent, but not a pure number")
    shown("pi", percent) shouldBe Display.Shown("𝛑", DisplayUnit.Radians, notPure)
    shown("sqrt(2)", percent) shouldBe Display.Shown("√2", DisplayUnit.Plain, notPure)
    shown("e", percent) shouldBe Display.Shown("e", DisplayUnit.Plain, notPure)
    shown("1 + sqrt(3)", percent).note shouldBe notPure
  }
  it should "show a measurement as a percentage, unless its uncertainty already is one" in {
    // A Gaussian uncertainty is never written as a percentage; a box one, here 100 × 9.81*, is: 981.0±0.051%.
    show("9.810(5)", percent) shouldBe "981.0(5)%"
    shown("9.81*", percent) shouldBe Display.Shown("9.81*", DisplayUnit.Plain, Some("set to percent, but its uncertainty is already a percentage"))
    shown("pi/2", degrees).note shouldBe None
  }
  it should "say which unit a value is shown in: the format's, or, if it sets none, the value's own" in {
    shown("pi/2").unit shouldBe DisplayUnit.Radians
    shown("pi/2", Format(unit = Some(DisplayUnit.Plain))).unit shouldBe DisplayUnit.Radians
    shown("1/3").unit shouldBe DisplayUnit.Plain
    shown("pi/2", degrees).unit shouldBe DisplayUnit.Degrees
    shown("1/4", percent).unit shouldBe DisplayUnit.Percent
  }
  it should "show a quantity's number in the format's style, then its units" in {
    show("2/3 * 1 m") shouldBe "⅔ m"
    show("2/3 * 1 m", Format(style = Some(Fraction), vulgar = Some(false))) shouldBe "2/3 m"
    show("2/3 * 1 m", decimals) shouldBe "0.<6> m"
    show("9.81 m/s²") shouldBe "9.81 m/s²"
  }
  it should "fit a quantity, units and all, to a width, or show hashes" in {
    show("16.50(5) s", width = Some(8)) shouldBe "16.* s"
    show("9.810(5) m/s²", width = Some(8)) shouldBe "########"
    show("2 m", width = Some(2)) shouldBe "##"
  }
  it should "show a quantity in the units its format gives, converted exactly where the factor is exact" in {
    show("9.810(5) m/s²", Format(in = Some("ft/s²"))) shouldBe "32.185(16) ft/s²"
    show("3 kg * 9.81 m/s²", Format(in = Some("N"))) shouldBe "29.43 N"
    show("1 m", Format(in = Some("ft"))) shouldBe "1250/381 ft"
    show("2 h + 30 min", Format(in = Some("h"))) shouldBe "2.5 h"
    show("2 m", Format(in = Some(""))) shouldBe "2 m"
  }
  it should "show a quantity in its own units if its format's can't be used, and say why" in {
    shown("2 m", Format(in = Some("s"))) shouldBe Display.Shown("2 m", inNote = Some("set to show in s, but it is in m, which measures something else"))
    shown("2 m", Format(in = Some("furlongs"))).inNote shouldBe Some("set to show in furlongs, but Number doesn't read furlongs as units")
    shown("2", Format(in = Some("m"))) shouldBe Display.Shown("2", inNote = Some("set to show in m, but it has no units"))
  }
  it should "show a quantity in its own units, whatever unit its format sets, and say why" in {
    shown("2 m", percent) shouldBe Display.Shown("2 m", DisplayUnit.Plain, Some("set to percent, but it is in m"))
    shown("2 m", degrees).note shouldBe Some("set to degrees, but it is in m")
  }

  private val commas = Format(commas = Some(true))
  private val dollars = Format(unit = Some(DisplayUnit.Dollars))

  behavior of "Display with commas"

  it should "group the digits of a whole number in threes" in {
    show("2^64 + 1", commas) shouldBe "18,446,744,073,709,551,617"
    show("999", commas) shouldBe "999"
    show("-1234567", commas) shouldBe "-1,234,567"
  }
  it should "group only the whole part of a decimal, and leave brackets and exponents alone" in {
    show("12345/10", commas) shouldBe "1,234.5"
    show("10000/7", commas.copy(style = Some(Decimal))) shouldBe "1,428.<571428>"
    Display.grouped("1.844674407370955≈E+19") shouldBe "1.844674407370955≈E+19"
    Display.grouped("12345.67(41)") shouldBe "12,345.67(41)"
    Display.grouped("2.5*E-12345") shouldBe "2.5*E-12345"
  }
  it should "group a quantity, and a percentage" in {
    show("1234 m", commas) shouldBe "1,234 m"
    show("12345", commas.copy(unit = Some(DisplayUnit.Percent))) shouldBe "1,234,500%"
  }
  it should "leave out the commas where they wouldn't fit the column" in {
    show("1234567", commas, Some(9)) shouldBe "1,234,567"
    show("1234567", commas, Some(8)) shouldBe "1234567"
  }

  behavior of "Display in a currency"

  it should "write the symbol first, and round to cents" in {
    show("1234.5", dollars) shouldBe "$1234.50"
    show("1/3", Format(unit = Some(DisplayUnit.Pounds))) shouldBe "£0.33"
    show("2/3", Format(unit = Some(DisplayUnit.Euros))) shouldBe "€0.67"
    show("12", dollars) shouldBe "$12.00"
    show("-1/8", dollars) shouldBe "-$0.13"
    show("-1/1000", dollars) shouldBe "$0.00"
  }
  it should "group the whole part with commas" in {
    show("1234567.891", dollars.copy(commas = Some(true))) shouldBe "$1,234,567.89"
  }
  it should "say why a value that isn't real can't be money" in {
    shown("2i", dollars).note shouldBe Some("set to dollars, but not a real number")
    shown("2 m", dollars).note shouldBe Some("set to dollars, but it is in m")
  }
  it should "give the amount in cents as the number shown" in {
    Display.number(Sheet.evaluate("1/3").toOption.get, dollars).render shouldBe "0.33"
  }
  it should "show # where the amount doesn't fit" in {
    show("1234567", dollars.copy(commas = Some(true)), Some(12)) shouldBe "$1234567.00"
    show("1234567", dollars, Some(5)) shouldBe "#####"
  }
}
