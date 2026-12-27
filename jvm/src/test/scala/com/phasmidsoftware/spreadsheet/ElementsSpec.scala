/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Valuable
import com.phasmidsoftware.number.algebra.eager.WholeNumber
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ElementsSpec extends AnyFlatSpec with Matchers {

  behavior of "Column"

  it should "decode single-letter names to 1..26" in {
    Column("A").index shouldBe 1
    Column("B").index shouldBe 2
    Column("Z").index shouldBe 26
  }
  it should "decode two-letter names spreadsheet-style, continuing from Z" in {
    Column("AA").index shouldBe 27
    Column("AB").index shouldBe 28
    Column("AZ").index shouldBe 52
    Column("BA").index shouldBe 53
    Column("ZZ").index shouldBe 702
  }
  it should "reject invalid names when it is created" in {
    an[IllegalArgumentException] should be thrownBy Column("")
    an[IllegalArgumentException] should be thrownBy Column("a")
    an[IllegalArgumentException] should be thrownBy Column("A1")
    an[IllegalArgumentException] should be thrownBy Column("AAA")
  }
  it should "be created from an index" in {
    Column(1) shouldBe Column("A")
    Column(Column.size) shouldBe Column("ZZ")
    an[IllegalArgumentException] should be thrownBy Column(0)
    an[IllegalArgumentException] should be thrownBy Column(Column.size + 1)
  }
  it should "turn an index back into its name" in {
    Seq("A", "Z", "AA", "AZ", "BA", "ZZ").foreach(n => Column(n).name shouldBe n)
    (1 to Column.size).foreach(i => Column(Column(i).name).index shouldBe i)
  }
  it should "be equal, and hash alike, for the same column" in {
    Column("AB") shouldBe Column(28)
    Column("AB").hashCode shouldBe Column(28).hashCode
  }
  it should "order by index" in {
    Seq(Column("AA"), Column("B"), Column("A")).sorted shouldBe Seq(Column("A"), Column("B"), Column("AA"))
  }

  behavior of "Elements"

  // A 3 x 3 grid whose element at (row r, column c) is 10 * r + c, so A1 is 11 and C3 is 33.
  private val elements: Elements =
    Elements.fromRows(Seq.tabulate(3, 3)((i, j) => WholeNumber(10 * (i + 1) + (j + 1))))

  it should "number rows and columns from 1" in {
    elements(1, Column("A")) shouldBe Some(WholeNumber(11))
    elements(2, Column("B")) shouldBe Some(WholeNumber(22))
    elements(3, Column("C")) shouldBe Some(WholeNumber(33))
    elements(1, Column("C")) shouldBe Some(WholeNumber(13))
  }
  it should "return None for an empty cell" in {
    elements(0, Column("A")) shouldBe None
    elements(4, Column("A")) shouldBe None
    elements(1, Column("D")) shouldBe None
    Elements.empty(1, Column("A")) shouldBe None
  }
  it should "return a row keyed by column" in {
    elements.row(2) shouldBe Map(Column("A") -> WholeNumber(21), Column("B") -> WholeNumber(22), Column("C") -> WholeNumber(23))
    elements.row(4) shouldBe empty
  }
  it should "return a column keyed by row" in {
    elements.column(Column("B")) shouldBe Map(1 -> WholeNumber(12), 2 -> WholeNumber(22), 3 -> WholeNumber(32))
    elements.column(Column("D")) shouldBe empty
  }
  it should "be built sparsely from individual cells" in {
    val sparse = Elements((1, Column("A")) -> WholeNumber(1), (5, Column("AA")) -> WholeNumber(2))
    sparse(1, Column("A")) shouldBe Some(WholeNumber(1))
    sparse(5, Column("AA")) shouldBe Some(WholeNumber(2))
    sparse(2, Column("A")) shouldBe None
    sparse.row(5) shouldBe Map(Column("AA") -> WholeNumber(2))
  }
  it should "reject rows below 1" in {
    an[IllegalArgumentException] should be thrownBy Elements((0, Column("A")) -> WholeNumber(1))
    an[IllegalArgumentException] should be thrownBy elements.updated(0, Column("A"), WholeNumber(1))
  }
  it should "update and remove cells without changing the original" in {
    val updated = elements.updated(1, Column("A"), WholeNumber(99)).updated(5, Column("E"), WholeNumber(55))
    updated(1, Column("A")) shouldBe Some(WholeNumber(99))
    updated(5, Column("E")) shouldBe Some(WholeNumber(55))
    elements(1, Column("A")) shouldBe Some(WholeNumber(11))
    val removed = updated.removed(1, Column("A"))
    removed(1, Column("A")) shouldBe None
    removed(1, Column("B")) shouldBe Some(WholeNumber(12))
  }
  it should "hide its representation" in {
    "val m: Map[(Int, Int), Valuable] = elements" shouldNot typeCheck
  }
}
