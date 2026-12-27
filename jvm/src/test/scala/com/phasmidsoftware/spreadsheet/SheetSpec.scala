/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellView, SheetView}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SheetSpec extends AnyFlatSpec with Matchers {

  behavior of "Sheet.evaluate"

  it should "keep values exact" in {
    Sheet.evaluate("42").map(_.render) shouldBe Right("42")
    Sheet.evaluate("1/3 + 1/6").map(_.render) shouldBe Right("½")
    Sheet.evaluate("""\pi/2""").map(_.render) shouldBe Right("½𝛑")
    Sheet.evaluate("""\sqrt{2}^2""").map(_.render) shouldBe Right("2")
    Sheet.evaluate("""\frac{1}{3}""").map(_.render) shouldBe Right("⅓")
  }
  it should "report input it can't parse" in {
    Sheet.evaluate("1 +").isLeft shouldBe true
    Sheet.evaluate("hello").isLeft shouldBe true
  }

  behavior of "Sheet"

  private val a1 = CellRef("A1")
  private val b2 = CellRef("B2")

  it should "start empty" in {
    Sheet.empty.view shouldBe SheetView(Nil)
    Sheet.empty.spreadsheet.render shouldBe ""
  }
  it should "evaluate a cell and keep what was typed" in {
    val sheet = Sheet.empty.updated(a1, """  \pi/2 """)
    sheet.view shouldBe SheetView(List(CellView("A1", """\pi/2""", "½𝛑", None)))
  }
  it should "keep a cell that can't be parsed, with its error" in {
    val view = Sheet.empty.updated(a1, "1 +").cell(a1)
    view.input shouldBe "1 +"
    view.display shouldBe ""
    view.error shouldBe defined
  }
  it should "replace a cell's value or error" in {
    val bad = Sheet.empty.updated(a1, "1 +")
    val good = bad.updated(a1, "1/3")
    good.cell(a1) shouldBe CellView("A1", "1/3", "⅓", None)
    good.updated(a1, "1 +").cell(a1).error shouldBe defined
    good.updated(a1, "1 +").spreadsheet.render shouldBe ""
  }
  it should "clear a cell given blank input" in {
    Sheet.empty.updated(a1, "1").updated(a1, "   ").view shouldBe SheetView(Nil)
  }
  it should "list cells in row then column order" in {
    val sheet = Sheet.empty.updated(b2, "2").updated(CellRef("C1"), "3").updated(a1, "1")
    sheet.view.cells.map(_.ref) shouldBe List("A1", "C1", "B2")
  }
  it should "render evaluated cells as text" in {
    val sheet = Sheet.empty.updated(a1, "1/3").updated(b2, """\sqrt{2}""")
    sheet.spreadsheet.render shouldBe
      """   A   B
        |1  ⅓
        |2     √2""".stripMargin
  }
}
