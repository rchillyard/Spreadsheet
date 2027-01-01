/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.FractionStyle.{Auto, Decimal, Fraction}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.json.*

class FormatSpec extends AnyFlatSpec with Matchers {

  private val decimal = Format(decimal = Some(true))
  private val fraction = Format(style = Some(Fraction))
  private val noGlyphs = Format(vulgar = Some(false))

  behavior of "Format"

  it should "take what it leaves unset from the format under it" in {
    decimal.over(fraction) shouldBe Format(Some(true), Some(Fraction), None)
    Format(style = Some(Decimal)).over(fraction) shouldBe Format(style = Some(Decimal))
    Format.empty.over(Format.default) shouldBe Format.default
  }
  it should "hide a format whose settings it all sets" in {
    Format(Some(true), Some(Auto), None).hides(decimal) shouldBe true
    Format(Some(true), Some(Auto), None).hides(noGlyphs) shouldBe false
    Format.empty.hides(Format.empty) shouldBe true
  }
  it should "be written in JSON with its style in lower case" in {
    Format(Some(true), Some(Fraction), None).toJson shouldBe """{"decimal":true,"style":"fraction"}"""
    """{"style":"DECIMAL"}""".fromJson[Format] shouldBe Right(Format(style = Some(Decimal)))
    """{"style":"roman"}""".fromJson[Format].isLeft shouldBe true
  }
  it should "write its unit in JSON as the unit's symbol" in {
    Format(unit = Some(DisplayUnit.Degrees)).toJson shouldBe """{"unit":"°"}"""
    Format(unit = Some(DisplayUnit.Plain)).toJson shouldBe """{"unit":"none"}"""
    DisplayUnit.values.foreach(u => Format(unit = Some(u)).toJson.fromJson[Format] shouldBe Right(Format(unit = Some(u))))
    Format(unit = Some(DisplayUnit.Euros)).toJson shouldBe """{"unit":"€"}"""
    """{"unit":"£"}""".fromJson[Format] shouldBe Right(Format(unit = Some(DisplayUnit.Pounds)))
    """{"unit":"furlong"}""".fromJson[Format].isLeft shouldBe true
    """{"unit":""}""".fromJson[Format].isLeft shouldBe true
  }
  it should "write commas in JSON, and take them from the format under it" in {
    Format(commas = Some(true)).toJson shouldBe """{"commas":true}"""
    Format(decimal = Some(true)).over(Format(commas = Some(true))) shouldBe Format(decimal = Some(true), commas = Some(true))
    Format(commas = Some(false)).hides(Format(commas = Some(true))) shouldBe true
    Format.default.commas shouldBe Some(false)
  }
  it should "write its font, bold and italic in JSON, and take them from the format under it" in {
    Format(font = Some(FontFamily.Serif), bold = Some(true)).toJson shouldBe """{"font":"serif","bold":true}"""
    """{"font":"MONO","italic":true}""".fromJson[Format] shouldBe Right(Format(font = Some(FontFamily.Mono), italic = Some(true)))
    """{"font":"comic"}""".fromJson[Format].isLeft shouldBe true
    Format(bold = Some(true)).over(Format(font = Some(FontFamily.Serif), bold = Some(false))) shouldBe Format(font = Some(FontFamily.Serif), bold = Some(true))
    Format(italic = Some(false)).hides(Format(italic = Some(true))) shouldBe true
    Format(bold = Some(true)).hides(Format(font = Some(FontFamily.Mono))) shouldBe false
    (Format.default.font, Format.default.bold, Format.default.italic) shouldBe (Some(FontFamily.Sans), Some(false), Some(false))
  }
  it should "take its unit from the format under it, if it sets none" in {
    Format(decimal = Some(true)).over(Format(unit = Some(DisplayUnit.Percent))) shouldBe Format(decimal = Some(true), unit = Some(DisplayUnit.Percent))
    Format(unit = Some(DisplayUnit.Degrees)).hides(Format(unit = Some(DisplayUnit.Percent))) shouldBe true
    decimal.hides(Format(unit = Some(DisplayUnit.Percent))) shouldBe false
  }

  it should "write its spill in JSON as none, or as a direction and a count" in {
    Format(spill = Some(Spill.Down(10))).toJson shouldBe """{"spill":"down 10"}"""
    Format(spill = Some(Spill.Right(5))).toJson shouldBe """{"spill":"right 5"}"""
    Format(spill = Some(Spill.Summary)).toJson shouldBe """{"spill":"none"}"""
    List(Spill.Summary, Spill.Down(1), Spill.Right(100)).foreach(s => Format(spill = Some(s)).toJson.fromJson[Format] shouldBe Right(Format(spill = Some(s))))
    """{"spill":"down 0"}""".fromJson[Format].isLeft shouldBe true
    """{"spill":"down 101"}""".fromJson[Format].isLeft shouldBe true
    """{"spill":"up 3"}""".fromJson[Format].isLeft shouldBe true
  }

  it should "take its spill from the format under it, if it sets none" in {
    Format(decimal = Some(true)).over(Format(spill = Some(Spill.Down(3)))) shouldBe Format(decimal = Some(true), spill = Some(Spill.Down(3)))
    Format(spill = Some(Spill.Summary)).hides(Format(spill = Some(Spill.Down(3)))) shouldBe true
    decimal.hides(Format(spill = Some(Spill.Down(3)))) shouldBe false
  }

  it should "write the units a quantity is shown in as given, trimmed, and empty for its own" in {
    Format(in = Some("ft/s²")).toJson shouldBe """{"in":"ft/s²"}"""
    """{"in":" ft "}""".fromJson[Format] shouldBe Right(Format(in = Some("ft")))
    """{"in":""}""".fromJson[Format] shouldBe Right(Format(in = Some("")))
    Format.default.in shouldBe Some("")
  }

  it should "take the units a quantity is shown in from the format under it, if it sets none" in {
    Format(decimal = Some(true)).over(Format(in = Some("ft"))) shouldBe Format(decimal = Some(true), in = Some("ft"))
    Format(in = Some("")).hides(Format(in = Some("ft"))) shouldBe true
    decimal.hides(Format(in = Some("ft"))) shouldBe false
  }

  behavior of "Spill"

  it should "place its terms down or to the right" in {
    Spill.Down(5).offset(3) shouldBe (3, 0)
    Spill.Right(5).offset(3) shouldBe (0, 3)
    Spill.Down(5).count shouldBe Some(5)
    Spill.Summary.count shouldBe None
  }

  behavior of "Formatting"

  private val b3 = CellRef("B3")

  it should "give an unformatted cell no settings" in {
    Formatting.empty.formatOf(b3) shouldBe Format.empty
  }
  it should "take each setting from the last rule that covers the cell and sets it" in {
    val f = Formatting.empty.applied(CellRange("B:B"), decimal).applied(CellRange("3:3"), fraction).applied(CellRange("A1:C5"), noGlyphs)
    f.formatOf(b3) shouldBe Format(Some(true), Some(Fraction), Some(false))
    f.formatOf(CellRef("B9")) shouldBe decimal
    f.formatOf(CellRef("D3")) shouldBe fraction
  }
  it should "let a later rule override an earlier one, whatever their shapes" in {
    val f = Formatting.empty.applied(b3.asRange, decimal).applied(CellRange("B:B"), Format(decimal = Some(false)))
    f.formatOf(b3).decimal shouldBe Some(false)
  }
  it should "drop a rule that a later one hides" in {
    val f = Formatting.empty.applied(CellRange("B2:C3"), decimal).applied(CellRange("B:C"), Format(decimal = Some(false), style = Some(Auto)))
    f.rules.map(_.range.name) shouldBe List("B:C")
  }
  it should "keep a rule that a later one hides only in part" in {
    Formatting.empty.applied(CellRange("B2:C3"), decimal).applied(CellRange("B2"), decimal).rules.size shouldBe 2
    Formatting.empty.applied(CellRange("B2"), Format(Some(true), Some(Fraction))).applied(CellRange("B:B"), decimal).rules.size shouldBe 2
  }
  it should "merge a format into the last rule when it is for the same range" in {
    val f = Formatting.empty.applied(b3.asRange, noGlyphs).applied(b3.asRange, fraction).applied(b3.asRange, decimal)
    f.rules shouldBe List(FormatRule(b3.asRange, Format(Some(true), Some(Fraction), Some(false))))
  }
  it should "not merge into an earlier rule for the same range, under a later one" in {
    val f = Formatting.empty.applied(b3.asRange, Format(Some(true), Some(Decimal)))
      .applied(CellRange("B:B"), Format(style = Some(Auto)))
      .applied(b3.asRange, noGlyphs)
    f.rules.size shouldBe 3
    f.formatOf(b3) shouldBe Format(Some(true), Some(Auto), Some(false))
  }
  it should "ignore an empty format" in {
    Formatting.empty.applied(CellRange("B:B"), Format.empty) shouldBe Formatting.empty
  }
  it should "clear the formats of a range" in {
    val f = Formatting.empty.applied(CellRange("B2:C3"), decimal)
    f.cleared(CellRange("A1:D4")) shouldBe Formatting.empty
  }
  it should "clear part of a rule by setting the defaults over it" in {
    val f = Formatting.empty.applied(CellRange("B:B"), decimal).cleared(b3.asRange)
    f.formatOf(b3) shouldBe Format.default
    f.formatOf(CellRef("B4")) shouldBe decimal
  }
  it should "set and unset a column's width" in {
    val f = Formatting.empty.withWidth(Column("B"), Some(12))
    f.widthOf(Column("B")) shouldBe Some(12)
    f.widthOf(Column("C")) shouldBe None
    f.withWidth(Column("B"), None) shouldBe Formatting.empty
    an[IllegalArgumentException] should be thrownBy f.withWidth(Column("B"), Some(0))
    an[IllegalArgumentException] should be thrownBy f.withWidth(Column("B"), Some(Formatting.maxWidth + 1))
  }
  it should "be written in JSON with widths keyed by column name" in {
    val f = Formatting.empty.applied(CellRange("B:B"), decimal).withWidth(Column("AA"), Some(8))
    f.toJson shouldBe """{"rules":[{"range":"B:B","format":{"decimal":true}}],"widths":{"AA":8}}"""
    f.toJson.fromJson[Formatting] shouldBe Right(f)
  }
  it should "reject a bad column or width in JSON" in {
    """{"rules":[],"widths":{"A1":8}}""".fromJson[Formatting].isLeft shouldBe true
    """{"rules":[],"widths":{"A":0}}""".fromJson[Formatting].isLeft shouldBe true
  }
  it should "set header rows and columns, and keep them in JSON only when there are some" in {
    val f = Formatting.empty.withHeaders(SheetHeaders(2, 1))
    f.isEmpty shouldBe false
    f.toJson shouldBe """{"rules":[],"widths":{},"headers":{"rows":2,"columns":1}}"""
    f.toJson.fromJson[Formatting] shouldBe Right(f)
    f.withHeaders(SheetHeaders.none) shouldBe Formatting.empty
    Formatting.empty.toJson shouldBe """{"rules":[],"widths":{}}"""
    an[IllegalArgumentException] should be thrownBy f.withHeaders(SheetHeaders(SheetHeaders.max + 1, 0))
    an[IllegalArgumentException] should be thrownBy f.withHeaders(SheetHeaders(0, -1))
    """{"rules":[],"widths":{},"headers":{"rows":-1,"columns":0}}""".fromJson[Formatting].isLeft shouldBe true
  }

  extension (ref: CellRef) private def asRange: CellRange = CellRange.cell(ref)
}
