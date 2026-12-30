package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Export.Values.{Numbers, Shown}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExportSpec extends AnyFlatSpec with Matchers {

  private def sheet(cells: (String, String)*): Sheet =
    cells.foldLeft(Sheet.empty)((s, c) => s.updated(CellRef(c._1), c._2))

  private def decimal(input: String): Option[String] = Export.decimal(Sheet.evaluate(input).toOption.get.number)

  // The rows of an export, without its byte order mark.
  private def rows(s: Sheet, values: Export.Values): List[String] =
    val csv = Export.csv(s, values)
    csv should startWith(Export.byteOrderMark)
    csv.drop(Export.byteOrderMark.length).split("\r\n").toList

  private val example =
    sheet("A1" -> "'Name", "B1" -> "1/3", "C1" -> "pi/2", "D1" -> "1 +", "A2" -> "'g", "B2" -> "9.810(5) m/s²", "C2" -> "2^100")
      .formatted(CellRange.cell(CellRef("C1")), Format(unit = Some(DisplayUnit.Degrees)))
      .formatted(CellRange.cell(CellRef("B2")), Format(in = Some("ft/s²")))
      .withWidth(Column("B"), Some(3))

  behavior of "Export.decimal"

  it should "write a whole number in all its digits, and any other real as the nearest Double" in {
    decimal("2^100") shouldBe Some("1267650600228229401496703205376")
    decimal("1/3") shouldBe Some("0.3333333333333333")
    decimal("3/2") shouldBe Some("1.5")
    decimal("sqrt(2)") shouldBe Some("1.4142135623730951")
    decimal("9.810(5)") shouldBe Some("9.81")
    decimal("sqrt(4)") shouldBe Some("2")
  }

  it should "give none for a value with no real decimal" in {
    decimal("2i") shouldBe None
    decimal("1/0") shouldBe None
  }

  behavior of "Export as shown"

  it should "write each cell as it is shown, at full width, and a cell with an error as empty" in {
    rows(example, Shown) shouldBe List("Name,⅓,90°", "g,32.185(16) ft/s²,1267650600228229401496703205376")
  }

  behavior of "Export as numbers"

  it should "write each number as a plain decimal, in the units it is shown in, and text as it is" in {
    rows(example, Numbers) shouldBe List("Name,0.3333333333333333,90", "g,32.18503937007874,1267650600228229401496703205376")
  }

  it should "write the terms of a spilled sequence as numbers, and a summarised sequence as it is shown" in {
    val s = sheet("A1" -> "primes", "A2" -> "fibonacci").formatted(CellRange.cell(CellRef("A1")), Format(spill = Some(Spill.Right(3))))
    val written = rows(s, Numbers)
    written.head shouldBe "2,3,5"
    written(1) should startWith("\"0, 1, 1, 2, 3, 5")
  }

  it should "name the file for the sheet and the way values are written" in {
    Export.fileName("showcase", Shown) shouldBe "showcase-shown.csv"
    Export.fileName("showcase", Numbers) shouldBe "showcase-numbers.csv"
    Export.Values.parse("NUMBERS") shouldBe Some(Numbers)
    Export.Values.parse("formulas") shouldBe None
  }
}
