/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Angle, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SpreadsheetSpec extends AnyFlatSpec with Matchers {

  behavior of "Elements.bounds"

  it should "be None for no elements" in {
    Elements.empty.bounds shouldBe None
  }
  it should "give the last row and column with a value" in {
    Elements((3, Column("B")) -> WholeNumber(1), (1, Column("D")) -> WholeNumber(2)).bounds shouldBe
      Some((3, Column("D")))
  }

  behavior of "Spreadsheet.render"

  it should "render an empty spreadsheet as the empty string" in {
    Spreadsheet(Elements.empty).render shouldBe ""
  }
  it should "render a full grid with column names and row numbers from 1" in {
    val elements = Elements.fromRows(Seq.tabulate(3, 3)((i, j) => WholeNumber(10 * (i + 1) + (j + 1))))
    Spreadsheet(elements).render shouldBe
      """    A   B   C
        |1  11  12  13
        |2  21  22  23
        |3  31  32  33""".stripMargin
  }
  it should "leave empty cells blank, starting from row 1 and column A" in {
    val elements = Elements((2, Column("C")) -> WholeNumber(7), (3, Column("A")) -> WholeNumber(-3))
    Spreadsheet(elements).render shouldBe
      """    A  B  C
        |1
        |2         7
        |3  -3""".stripMargin
  }
  it should "size columns by displayed characters, not Chars" in {
    val angle = Angle(Rational.half)
    angle.render shouldBe "½𝛑"
    val elements = Elements((1, Column("A")) -> angle, (2, Column("A")) -> WholeNumber(100))
    Spreadsheet(elements).render shouldBe
      """     A
        |1   ½𝛑
        |2  100""".stripMargin
  }
}
