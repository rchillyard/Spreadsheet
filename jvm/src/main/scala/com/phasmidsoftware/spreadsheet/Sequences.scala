package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.eager.{Eager, RationalNumber, WholeNumber}
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.Sequence
import com.phasmidsoftware.number.top.Quantity
import com.phasmidsoftware.spreadsheet.Api.Terms

/**
  * The sequences a cell can hold (rchillyard/Spreadsheet#2), as Number's formula grammar reads them
  * (rchillyard/Number#1101):
  *
  *  - `primes`: 2, 3, 5, 7, 11, …
  *  - `fibonacci`: 1, 1, 2, 3, 5, …, so that `term(fibonacci, n)` is the n-th Fibonacci number.
  *  - `convergents(x)`: the convergents of x's continued fraction. They are finite for a rational x, such as 3/7,
  *    and infinite for π, e, φ, √2, √3 and √19, the irrationals whose continued fractions Number knows.
  *  - `take(s, n)`: the first n terms of the sequence s.
  *
  * A formula that refers to a cell holding a sequence gets the sequence itself, so `term(A1, 10)` and
  * `take(A1, 5)` work when A1 holds `primes`.
  */
object Sequences:
  /**
    * The sequence that a formula's value is, if it is one.
    */
  def of(q: Quantity[?]): Option[Sequence] = Sequence.of(Quantity.lazify(q.value))

  /**
    * The terms of `sequence` as numbers. A whole term is a whole number, so it is shown as one in any format.
    */
  def numbers(sequence: Sequence): LazyList[Eager] = sequence.terms.map(number)

  /**
    * The terms of `sequence`, as many as fit in `width` characters, separated by commas and ending with "…" if
    * there are more: `2, 3, 5, 7, …`. With no width, as many as fit in [[defaultWidth]]. Each term is shown as
    * `format` shows a number, so that convergents follow the cell's fraction and decimal settings.
    *
    * The first term is always shown, unless it alone doesn't fit: then the summary is all #, as a number is.
    */
  def summary(sequence: Sequence, format: Format, width: Option[Int]): String = summary(terms(sequence, format), width)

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
  def terms(sequence: Sequence, format: Format): Terms =
    // Terms are separated by commas, so their digits aren't grouped with them: 1,346,269 would read as three terms.
    val ungrouped = format.copy(commas = Some(false))
    val shown = numbers(sequence).take(maxTerms).map(Display.plain(_, ungrouped, None))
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

  private def number(r: Rational): Eager = if r.isWhole then WholeNumber(r.n) else RationalNumber(r)

  private def length(s: String): Int = s.codePointCount(0, s.length)
