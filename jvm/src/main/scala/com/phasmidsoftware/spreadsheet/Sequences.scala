package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.{ContinuedFraction, Primes}
import com.phasmidsoftware.spreadsheet.Api.Terms

/**
  * A sequence that a cell can hold: lazy, and possibly infinite. Only the terms that are shown are computed.
  *
  * @param name  how the sequence is described, e.g. "the primes" or "the convergents of π".
  * @param terms the terms, in order.
  */
final case class NamedSequence(name: String, terms: LazyList[Eager])

/**
  * The sequences a cell can hold, by name (rchillyard/Spreadsheet#2).
  *
  *  - `primes`: 2, 3, 5, 7, 11, …
  *  - `fibonacci`: 0, 1, 1, 2, 3, 5, …
  *  - `convergents(x)`, for the continued fractions that Number knows: `pi`, `e`, `phi`, `sqrt(2)`,
  *    `sqrt(3)` and `sqrt(19)` (or 𝛑, 𝛗, √2, √3, √19). The convergents of π are 3, 22/7, 333/106, 355/113, …
  *
  * TEMPORARY: Number's plain grammar has no sequences yet (rchillyard/Number#1101), so the server recognises
  * these names itself, before a formula is parsed. Once the grammar reads sequences, this should give way to it.
  */
object Sequences:
  /**
    * The sequence that `input` names, if it names one. Spaces are ignored, and case, except in the
    * continued fractions' Greek letters.
    */
  def parse(input: String): Option[NamedSequence] =
    input.filterNot(_.isWhitespace).toLowerCase match {
      case "primes" => Some(NamedSequence("the primes", Primes.allPrimes.map(p => WholeNumber(p.n))))
      case "fibonacci" => Some(NamedSequence("the Fibonacci numbers", fibonacci.map(WholeNumber(_))))
      case s"convergents($x)" => continuedFractions.get(x).map { (name, cf) =>
        NamedSequence(s"the convergents of $name", cf.convergents.map(RationalNumber(_)))
      }
      case _ => None
    }

  /**
    * The terms of `sequence`, as many as fit in `width` characters, separated by commas and ending with "…" if
    * there are more: `2, 3, 5, 7, …`. With no width, as many as fit in [[defaultWidth]]. Each term is shown as
    * `format` shows a number, so that convergents follow the cell's fraction and decimal settings.
    *
    * The first term is always shown, unless it alone doesn't fit: then the summary is all #, as a number is.
    */
  def summary(sequence: NamedSequence, format: Format, width: Option[Int]): String = summary(terms(sequence, format), width)

  /**
    * The first terms of `terms`, as [[summary]] shows them in `width` characters, or in [[defaultWidth]].
    */
  def summary(terms: Terms, width: Option[Int]): String =
    val w = width.getOrElse(defaultWidth)
    val n = (1 to terms.shown.size).takeWhile(n => length(terms.summary(n)) <= w).lastOption.getOrElse(0)
    if n > 0 then terms.summary(n) else if terms.shown.isEmpty then "" else "#" * w

  /**
    * The first terms of `sequence`, each shown as `format` shows a number: enough to fill [[termsWidth]]
    * characters, the widest a browser is likely to show, and no more than [[maxTerms]].
    */
  def terms(sequence: NamedSequence, format: Format): Terms =
    val shown = sequence.terms.take(maxTerms).map(Display.plain(_, format, None))
    // The number of terms whose summary, with each one before it, is no wider than termsWidth; and one more.
    val widths = shown.map(length(_) + 2).scanLeft(0)(_ + _).tail
    val n = widths.takeWhile(_ <= termsWidth).size + 1
    Terms(shown.take(n).toList, shown.lengthCompare(n) > 0)

  /**
    * How many characters a summary takes in a column that fits its contents.
    */
  val defaultWidth: Int = 30

  /**
    * How many characters of terms the browser is given to fit to a cell.
    */
  val termsWidth: Int = 200

  // The most terms a summary will compute, however wide its column: a guard against slow terms.
  private val maxTerms = 100

  private def length(s: String): Int = s.codePointCount(0, s.length)

  private lazy val fibonacci: LazyList[BigInt] = BigInt(0) #:: BigInt(1) #:: fibonacci.zip(fibonacci.tail).map(_ + _)

  // The continued fractions that Number names, by the names a formula would use for them, lower-cased.
  private val continuedFractions: Map[String, (String, ContinuedFraction)] =
    val pi = "π" -> ContinuedFraction.PiSimple
    val e = "e" -> ContinuedFraction.E
    val phi = "φ" -> ContinuedFraction.phi
    val root2 = "√2" -> ContinuedFraction.root2
    val root3 = "√3" -> ContinuedFraction.root3
    val root19 = "√19" -> ContinuedFraction.root19
    Map(
      "pi" -> pi, "𝛑" -> pi, "π" -> pi,
      "e" -> e,
      "phi" -> phi, "𝛗" -> phi, "φ" -> phi,
      "sqrt(2)" -> root2, "√2" -> root2,
      "sqrt(3)" -> root3, "√3" -> root3,
      "sqrt(19)" -> root19, "√19" -> root19
    )
