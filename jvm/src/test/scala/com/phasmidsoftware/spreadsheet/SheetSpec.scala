/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellView, SheetView}
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.SpanSugar.convertIntToGrainOfTime

class SheetSpec extends AnyFlatSpec with Matchers {

  /**
    * A sheet with the given cells set, in order.
    */
  private def sheet(cells: (String, String)*): Sheet =
    cells.foldLeft(Sheet.empty) { case (s, (ref, input)) => s.updated(CellRef(ref), input) }

  private def display(s: Sheet, ref: String): String = s.cell(CellRef(ref)).display

  private def error(s: Sheet, ref: String): Option[String] = s.cell(CellRef(ref)).error

  behavior of "Sheet.evaluate"

  it should "keep values exact" in {
    Sheet.evaluate("42").map(_.render) shouldBe Right("42")
    Sheet.evaluate("1/3 + 1/6").map(_.render) shouldBe Right("½")
    Sheet.evaluate("pi/2").map(_.render) shouldBe Right("½𝛑")
    Sheet.evaluate("sqrt(2)").map(_.render) shouldBe Right("√2")
    Sheet.evaluate("sqrt(2)^2").map(_.render) shouldBe Right("2")
    Sheet.evaluate("22/7").map(_.render) shouldBe Right("22/7")
  }
  it should "report input it can't parse" in {
    Sheet.evaluate("1 +").isLeft shouldBe true
    Sheet.evaluate("hello").isLeft shouldBe true
  }
  it should "report a reference to another sheet" in {
    Sheet.evaluate("Sheet2!A1") shouldBe Left("other sheets aren't supported yet: Sheet2!A1")
  }

  behavior of "Sheet"

  private val a1 = CellRef("A1")

  it should "start empty" in {
    Sheet.empty.view shouldBe SheetView("Sheet1", Nil)
    Sheet.empty.spreadsheet.render shouldBe ""
  }
  it should "evaluate a cell and keep what was typed" in {
    Sheet.empty.updated(a1, "  pi/2 ").view shouldBe SheetView("Sheet1", List(CellView("A1", "pi/2", "½𝛑", None, unit = Some(DisplayUnit.Radians))))
  }
  it should "keep a cell that can't be parsed, with its error" in {
    val view = sheet("A1" -> "1 +").cell(a1)
    view.input shouldBe "1 +"
    view.display shouldBe ""
    view.error shouldBe defined
  }
  it should "replace a cell's value or error" in {
    sheet("A1" -> "1 +", "A1" -> "1/3").cell(a1) shouldBe CellView("A1", "1/3", "⅓", None, unit = Some(DisplayUnit.Plain))
    error(sheet("A1" -> "1/3", "A1" -> "1 +"), "A1") shouldBe defined
  }
  it should "clear a cell given blank input" in {
    sheet("A1" -> "1", "A1" -> "   ").view shouldBe SheetView("Sheet1", Nil)
  }
  it should "list cells in row then column order" in {
    sheet("B2" -> "2", "C1" -> "3", "A1" -> "1").view.cells.map(_.ref) shouldBe List("A1", "C1", "B2")
  }

  behavior of "Sheet with references"

  it should "evaluate a formula that refers to other cells, exactly" in {
    val s = sheet("A1" -> "1/3", "A2" -> "A1 * 3", "B1" -> "pi * A1", "B2" -> "sqrt(A2 * 2)")
    display(s, "A2") shouldBe "1"
    display(s, "B1") shouldBe "⅓𝛑"
    display(s, "B2") shouldBe "√2"
  }
  it should "keep a root over a product with a reference exact (Number #1040)" in {
    display(sheet("A1" -> "3/2", "A2" -> "sqrt(A1 * 2)"), "A2") shouldBe "√3"
  }
  it should "keep a sum and a product of sums with a root exact (Number #1047, #1053)" in {
    val s = sheet("A4" -> "sqrt(3)", "B1" -> "(1+A4)*(A4-1)", "B2" -> "1 + A4")
    display(s, "B1") shouldBe "2"
    display(s, "B2") shouldBe "(1 + √3)"
  }
  it should "follow a chain of references, whatever order the cells were set in" in {
    val s = sheet("C1" -> "B1 + 1", "B1" -> "A1 * 2", "A1" -> "5")
    display(s, "C1") shouldBe "11"
  }
  it should "recalculate the cells that refer to a cell when it changes" in {
    val s = sheet("A1" -> "2", "B1" -> "A1^2")
    display(s, "B1") shouldBe "4"
    display(s.updated(a1, "1/2"), "B1") shouldBe "¼"
  }
  it should "count an empty cell as 0" in {
    display(sheet("A1" -> "Z99 + 1"), "A1") shouldBe "1"
    display(sheet("A1" -> "B1 + 1", "B1" -> "7", "B1" -> ""), "A1") shouldBe "1"
  }
  it should "report a cell that refers to a cell with an error" in {
    val s = sheet("A1" -> "1 +", "A2" -> "A1 + 1", "A3" -> "A2 * 2")
    error(s, "A2") shouldBe Some("refers to A1, which can't be evaluated")
    error(s, "A3") shouldBe Some("refers to A2, which can't be evaluated")
  }
  it should "report each cell on a circular reference, and stop" in {
    failAfter(10.seconds) {
      val s = sheet("A1" -> "B1 + 1", "B1" -> "C1 + 1", "C1" -> "A1 + 1", "D1" -> "D1 * 2", "E1" -> "B1 + 1")
      error(s, "A1") shouldBe Some("circular reference: A1 → B1 → C1 → A1")
      error(s, "B1") shouldBe Some("circular reference: B1 → C1 → A1 → B1")
      error(s, "C1") shouldBe Some("circular reference: C1 → A1 → B1 → C1")
      error(s, "D1") shouldBe Some("circular reference: D1 → D1")
      error(s, "E1") shouldBe Some("refers to B1, which can't be evaluated")
    }
  }
  it should "evaluate again once a circular reference is broken" in {
    val s = sheet("A1" -> "B1 + 1", "B1" -> "A1 + 1")
    display(s.updated(CellRef("B1"), "10"), "A1") shouldBe "11"
  }
  it should "render evaluated cells as text, leaving out cells with errors" in {
    val s = sheet("A1" -> "1/3", "B2" -> "sqrt(2)", "B1" -> "1 +")
    s.spreadsheet.render shouldBe
      """   A   B
        |1  ⅓
        |2     √2""".stripMargin
  }
  it should "be called Sheet1 unless named" in {
    Sheet.empty.name shouldBe "Sheet1"
    Sheet.named("budget").name shouldBe "budget"
    Sheet.named("budget").view shouldBe SheetView("budget", Nil)
    an[IllegalArgumentException] should be thrownBy Sheet.named("my budget")
    an[IllegalArgumentException] should be thrownBy Sheet.named("2024")
  }
  it should "resolve a reference that names this sheet" in {
    val s = sheet("A1" -> "1/3", "B1" -> "Sheet1!A1 * 3")
    display(s, "B1") shouldBe "1"
    val t = Sheet.named("budget").updated(a1, "1/3").updated(CellRef("B1"), "budget!A1 + A1")
    display(t, "B1") shouldBe "⅔"
    t.cell(CellRef("C1")).error shouldBe None
    t.updated(CellRef("C1"), "Sheet1!A1").cell(CellRef("C1")).error shouldBe Some("other sheets aren't supported yet: Sheet1!A1")
  }
  it should "show each cell in its format and its column's width" in {
    val s = sheet("A1" -> "1/3", "B1" -> "A1 * 3/2", "B2" -> "pi/2")
      .formatted(CellRange("B:B"), Format(style = Some(FractionStyle.Fraction), vulgar = Some(false)))
      .formatted(CellRange("B2"), Format(decimal = Some(true)))
      .withWidth(Column("B"), Some(6))
    display(s, "A1") shouldBe "⅓"
    display(s, "B1") shouldBe "1/2"
    display(s, "B2") shouldBe "1.571*"
    s.view.formatting shouldBe s.formatting
    s.withWidth(Column("B"), None).updated(CellRef("B2"), "pi/2").cell(CellRef("B2")).display shouldBe "1.570796326794897≈"
  }
  it should "show text, with no value, for an input that starts with an apostrophe" in {
    val s = sheet("A1" -> "'Total", "B1" -> "A1 + 1", "C1" -> "'", "D1" -> "'1/3")
    s.cell(a1) shouldBe CellView("A1", "'Total", "Total", None)
    s.cell(CellRef("C1")).display shouldBe ""
    display(s, "D1") shouldBe "1/3"
    s.cell(CellRef("B1")).error shouldBe Some("refers to A1, which holds text")
    sheet("A1" -> "'x", "B1" -> "'y", "C1" -> "A1 * B1").cell(CellRef("C1")).error shouldBe Some("refers to A1, B1, which hold text")
  }
  it should "find a cycle through a reference that names this sheet" in {
    val s = sheet("A1" -> "Sheet1!B1", "B1" -> "A1")
    s.cell(a1).error shouldBe Some("circular reference: A1 → B1 → A1")
  }

  behavior of "ErrorLog"

  it should "log a cell's error once, and again when its formula changes" in {
    val ref = CellRef("Z99")
    val e = IllegalArgumentException("bad formula")
    ErrorLog.report(ref, "1 +", e) shouldBe true
    ErrorLog.report(ref, "1 +", e) shouldBe false
    ErrorLog.report(ref, "2 +", e) shouldBe true
  }

  it should "be told of a cell that can't be parsed, but not of a text cell" in {
    val s = sheet("Y98" -> "'text", "Y99" -> "1 + * 2")
    s.cell(CellRef("Y98")).error shouldBe None
    error(s, "Y99") shouldBe defined
    ErrorLog.hasLogged(CellRef("Y98"), "'text") shouldBe false
    ErrorLog.hasLogged(CellRef("Y99"), "1 + * 2") shouldBe true
  }

  it should "be told of the root cause, not of the cells that refer to it" in {
    val s = sheet("X97" -> "1 + * 3", "X98" -> "X97 + 1", "X99" -> "X98 * 2")
    error(s, "X99") shouldBe Some("refers to X98, which can't be evaluated")
    ErrorLog.hasLogged(CellRef("X97"), "1 + * 3") shouldBe true
    ErrorLog.hasLogged(CellRef("X98"), "X97 + 1") shouldBe false
    ErrorLog.hasLogged(CellRef("X99"), "X98 * 2") shouldBe false
  }

  it should "say what is wrong with a formula that doesn't parse, and where" in {
    val s = sheet("A1" -> "1 + * 2", "A2" -> "foo(2)", "A3" -> "(1 + 2", "A4" -> "2 m + 1 s")
    s.cell(CellRef("A1")) shouldBe CellView("A1", "1 + * 2", "", Some("'*' is not expected here"), errorColumn = Some(4))
    s.cell(CellRef("A2")).error shouldBe Some("unknown function foo")
    s.cell(CellRef("A2")).errorColumn shouldBe Some(0)
    s.cell(CellRef("A3")).error shouldBe Some("the formula ends too soon: expected )")
    s.cell(CellRef("A3")).errorColumn shouldBe Some(6)
    s.cell(CellRef("A4")).errorColumn shouldBe None
  }

  behavior of "Sheet with quantities"

  it should "evaluate a formula whose numbers carry units" in {
    Sheet.evaluate("9.810(5) m/s² * (16.50(5) s / (2*pi))^2").map(_.render) shouldBe Right("67.65(41) m")
    Sheet.evaluate("1 m * 1 m").map(_.render) shouldBe Right("1 m²")
    Sheet.evaluate("1/3").map(_.isPure) shouldBe Right(true)
  }

  it should "give a sum in the unit both operands reach with an exact decimal, else the left operand's" in {
    Sheet.evaluate("2 m + 30 cm").map(_.render) shouldBe Right("2.3 m")
    Sheet.evaluate("30 cm + 2 m").map(_.render) shouldBe Right("230 cm")
    Sheet.evaluate("1 in + 1 mm").map(_.render) shouldBe Right("26.4 mm")
  }

  it should "give a formula the units of the cells it refers to" in {
    val s = sheet("A1" -> "9.810(5) m/s²", "A2" -> "16.50(5) s", "A3" -> "A1 * (A2 / (2*pi))^2", "A4" -> "A3 / A2^2")
    display(s, "A1") shouldBe "9.810(5) m/s²"
    display(s, "A3") shouldBe "67.65(41) m"
    display(s, "A4") shouldBe "0.2485(21) m/s²"
  }

  it should "say why units don't combine" in {
    val s = sheet("A1" -> "1 m + 1 s", "A2" -> "sin(1 m)", "A3" -> "2 m", "A4" -> "A3 + 1 s")
    error(s, "A1") shouldBe Some("cannot add a quantity in m to one in s")
    error(s, "A2") shouldBe Some("sin needs a dimensionless argument, not one in m")
    error(s, "A4") shouldBe Some("cannot add a quantity in m to one in s")
  }

  it should "blame a cell with no value, not the units it lacks" in {
    val s = sheet("W97" -> "1 + * 4", "W98" -> "W97 + 1 m", "W99" -> "'text", "V99" -> "W99 + 1 m")
    error(s, "W98") shouldBe Some("refers to W97, which can't be evaluated")
    error(s, "V99") shouldBe Some("refers to W99, which holds text")
    ErrorLog.hasLogged(CellRef("W98"), "W97 + 1 m") shouldBe false
  }

  it should "not show a quantity in percent, radians or degrees, and say why" in {
    val s = sheet("A1" -> "2 m").formatted(CellRange.cell(CellRef("A1")), Format(unit = Some(DisplayUnit.Percent)))
    display(s, "A1") shouldBe "2 m"
    s.cell(CellRef("A1")).note shouldBe Some("set to percent, but it is in m")
  }

  it should "show a quantity in the units its format gives, without changing its value" in {
    val s = sheet("A1" -> "2 m", "A2" -> "A1 * 2", "A3" -> "3").formatted(CellRange("A:A"), Format(in = Some("cm")))
    display(s, "A1") shouldBe "200 cm"
    display(s, "A2") shouldBe "400 cm"
    s.cell(CellRef("A1")).inNote shouldBe None
    s.cell(CellRef("A3")).inNote shouldBe Some("set to show in cm, but it has no units")
    Sheet.evaluate("2 m").map(_.render) shouldBe Right("2 m")
  }
}
