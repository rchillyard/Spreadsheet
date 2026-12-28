/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.json.*

class CellRangeSpec extends AnyFlatSpec with Matchers {

  behavior of "CellRange.parse"

  it should "read each kind of range, and name it back" in {
    Seq("B3", "A1:C5", "B:B", "B:D", "3:3", "3:5", "AA10:AB12").foreach(s => CellRange(s).name shouldBe s)
  }
  it should "put the corners in order" in {
    CellRange("C5:A1").name shouldBe "A1:C5"
    CellRange("A5:C1").name shouldBe "A1:C5"
    CellRange("D:B").name shouldBe "B:D"
    CellRange("5:3").name shouldBe "3:5"
  }
  it should "write a one-cell block as the cell" in {
    CellRange("B3:B3").name shouldBe "B3"
  }
  it should "accept lower case and spaces around" in {
    CellRange(" b:d ").name shouldBe "B:D"
  }
  it should "reject what isn't a range" in {
    Seq("", "A", "1", "A0", "A1:", ":B", "0:3", "AAA1", "A1:B", "A1-B2").foreach(s => CellRange.parse(s) shouldBe None)
    an[IllegalArgumentException] should be thrownBy CellRange("A1:")
  }

  behavior of "CellRange.contains"

  it should "contain the cells of a block" in {
    val r = CellRange("B2:C3")
    Seq("B2", "C2", "B3", "C3").foreach(s => r.contains(CellRef(s)) shouldBe true)
    Seq("A2", "D2", "B1", "B4").foreach(s => r.contains(CellRef(s)) shouldBe false)
  }
  it should "contain every row of whole columns, and every column of whole rows" in {
    CellRange("B:C").contains(CellRef("C1000")) shouldBe true
    CellRange("B:C").contains(CellRef("D1")) shouldBe false
    CellRange("3:4").contains(CellRef("ZZ4")) shouldBe true
    CellRange("3:4").contains(CellRef("A5")) shouldBe false
  }

  behavior of "CellRange.covers and overlaps"

  it should "cover a range inside it" in {
    CellRange("A1:C5").covers(CellRange("B2:C3")) shouldBe true
    CellRange("A1:C5").covers(CellRange("B2:D3")) shouldBe false
    CellRange("B:C").covers(CellRange("B2:C30")) shouldBe true
    CellRange("B:C").covers(CellRange("2:3")) shouldBe false
    CellRange("A1:C5").covers(CellRange("B:B")) shouldBe false
    CellRange("2:3").covers(CellRange("A2:ZZ3")) shouldBe true
  }
  it should "overlap a range it shares a cell with" in {
    CellRange("A1:B2").overlaps(CellRange("B2:C3")) shouldBe true
    CellRange("A1:B2").overlaps(CellRange("C3:D4")) shouldBe false
    CellRange("B:B").overlaps(CellRange("3:3")) shouldBe true
    CellRange("B:B").overlaps(CellRange("C1:C9")) shouldBe false
  }

  behavior of "CellRange.wholeColumns and wholeRows"

  it should "give the columns or rows a range takes in full" in {
    CellRange("B:D").wholeColumns.map(_.map(_.name)) shouldBe Some(Seq("B", "C", "D"))
    CellRange("B1:D9").wholeColumns shouldBe None
    CellRange("3:5").wholeRows shouldBe Some((3, 5))
    CellRange("B:D").wholeRows shouldBe None
  }

  behavior of "CellRange JSON"

  it should "be written as its name" in {
    CellRange("A1:C5").toJson shouldBe "\"A1:C5\""
    "\"B:D\"".fromJson[CellRange] shouldBe Right(CellRange("B:D"))
    "\"B\"".fromJson[CellRange].isLeft shouldBe true
  }
}
