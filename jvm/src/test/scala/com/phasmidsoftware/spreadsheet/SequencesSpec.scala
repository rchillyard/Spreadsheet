/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SequencesSpec extends AnyFlatSpec with Matchers {

  private def summary(input: String, width: Option[Int] = None, format: Format = Format.default): String =
    Sequences.summary(Sequences.parse(input).get, format, width)

  behavior of "Sequences.parse"

  it should "know the named sequences, ignoring spaces and case" in {
    Sequences.parse("primes").map(_.name) shouldBe Some("the primes")
    Sequences.parse(" Fibonacci ").map(_.name) shouldBe Some("the Fibonacci numbers")
    Sequences.parse("convergents(pi)").map(_.name) shouldBe Some("the convergents of π")
    Sequences.parse("convergents( sqrt(2) )").map(_.name) shouldBe Some("the convergents of √2")
    Sequences.parse("convergents(𝛗)").map(_.name) shouldBe Some("the convergents of φ")
  }

  it should "know nothing else" in {
    Sequences.parse("1/3") shouldBe None
    Sequences.parse("convergents(7)") shouldBe None
    Sequences.parse("'primes") shouldBe None
  }

  behavior of "Sequences.summary"

  it should "show as many terms as fit, then …" in {
    summary("primes", Some(20)) shouldBe "2, 3, 5, 7, 11, …"
    summary("fibonacci", Some(24)) shouldBe "0, 1, 1, 2, 3, 5, 8, …"
    summary("primes", Some(4)) shouldBe "2, …"
  }

  it should "show # when not even the first term fits" in {
    summary("primes", Some(3)) shouldBe "###"
  }

  it should "fit the default width when the column has none" in {
    val s = summary("primes")
    s should startWith("2, 3, 5, 7, 11, 13")
    s should endWith(", …")
    s.codePointCount(0, s.length) should be <= Sequences.defaultWidth
  }

  it should "show convergents as exact fractions, or as decimals in a decimal format" in {
    summary("convergents(pi)", Some(30)) should startWith("3, 22/7, 333/106, 355/113")
    summary("convergents(phi)", Some(30), Format.default.copy(decimal = Some(true))) should startWith("1, 2, 1.5, 1.<6>")
  }

  behavior of "a sheet with a sequence"

  it should "show the summary, with no error" in {
    val view = Sheet.empty.updated(CellRef("A1"), "primes").cell(CellRef("A1"))
    view.terms.map(_.shown.take(4)) shouldBe Some(List("2", "3", "5", "7"))
    view.error shouldBe None
    view.display should startWith("2, 3, 5")
  }

  behavior of "Sequences.terms"

  it should "give the browser enough terms to fill a wide column, and say there are more" in {
    val terms = Sequences.terms(Sequences.parse("primes").get, Format.default)
    terms.more shouldBe true
    terms.summary(terms.shown.size).length should be > Sequences.termsWidth
    terms.summary(terms.shown.size - 1).length should be <= Sequences.termsWidth + 3
  }

  it should "refuse arithmetic on a sequence, as on text" in {
    val s = Sheet.empty.updated(CellRef("A1"), "primes").updated(CellRef("A2"), "A1 + 1")
    s.cell(CellRef("A2")).error shouldBe Some("refers to A1, which holds a sequence")
  }

  it should "say what several cells hold" in {
    val s = Sheet.empty
      .updated(CellRef("A1"), "primes").updated(CellRef("B1"), "'text").updated(CellRef("C1"), "fibonacci")
      .updated(CellRef("A2"), "A1 * C1").updated(CellRef("B2"), "A1 + B1")
    s.cell(CellRef("A2")).error shouldBe Some("refers to A1, C1, which hold sequences")
    s.cell(CellRef("B2")).error shouldBe Some("refers to A1, B1, which hold text or sequences")
  }
}
