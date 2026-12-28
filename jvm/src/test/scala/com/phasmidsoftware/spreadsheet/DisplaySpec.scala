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
    show("1/3", Format(decimal = Some(true)), Some(8)) shouldBe "0.33333*"
    show("pi/2", Format(decimal = Some(true)), Some(6)) shouldBe "1.571*"
    show("pi/2", Format(decimal = Some(true))) shouldBe "1.570796326794897≈"
  }
  it should "show a value with no decimal as it is written" in {
    show("i", Format(decimal = Some(true))) shouldBe "√-1"
    show("i", Format(decimal = Some(true)), Some(2)) shouldBe "##"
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
}
