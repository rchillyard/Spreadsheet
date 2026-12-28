/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, CellView, SheetView}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.json.*

// These run on both the JVM and Scala.js.
class CellRefSpec extends AnyFlatSpec with Matchers {

  behavior of "CellRef"

  it should "decode cell names" in {
    CellRef("A1") shouldBe CellRef(1, Column("A"))
    CellRef("C12") shouldBe CellRef(12, Column("C"))
    CellRef("AB3") shouldBe CellRef(3, Column(28))
    CellRef("ZZ999") shouldBe CellRef(999, Column("ZZ"))
  }
  it should "turn back into its name" in {
    Seq("A1", "C12", "AB3", "ZZ999").foreach(n => CellRef(n).name shouldBe n)
  }
  it should "reject invalid names" in {
    Seq("", "A", "1", "A0", "A01", "a1", "AAA1", "1A", "A1 ").foreach { n =>
      CellRef.parse(n) shouldBe None
      an[IllegalArgumentException] should be thrownBy CellRef(n)
    }
  }
  it should "reject rows below 1" in {
    an[IllegalArgumentException] should be thrownBy CellRef(0, Column("A"))
  }
  it should "order by row, then column" in {
    Seq("B2", "A2", "C1", "A1").map(CellRef(_)).sorted.map(_.name) shouldBe Seq("A1", "C1", "A2", "B2")
  }

  behavior of "Api"

  it should "round-trip a sheet through JSON" in {
    val sheet = SheetView("Sheet1", List(CellView("A1", "\\pi/2", "½𝛑", None), CellView("B1", "1 +", "", Some("oops"))))
    sheet.toJson.fromJson[SheetView] shouldBe Right(sheet)
  }
  it should "decode a cell update" in {
    """{"input":"1/3"}""".fromJson[CellUpdate] shouldBe Right(CellUpdate("1/3"))
  }
}
