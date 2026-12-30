package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Renderable
import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.dimensions.core.{Dimension, Dimensionless}
import com.phasmidsoftware.number.parse.UnitsParser
import com.phasmidsoftware.number.top.{PhysicalUnit, Quantity}

/**
  * The value of a cell: a number, and the unit it is in, such as 67.65(41) m. A number with no unit, such as ⅓
  * or ½𝛑, is in Number's `Dimensionless`, whose symbol is empty.
  *
  * Number's `Quantity` holds any `Valuable`, which may be an expression not yet evaluated; a cell's value is
  * always evaluated, so it is kept as an `Eager`.
  *
  * @param number the number, evaluated.
  * @param unit   the unit it is in.
  */
final case class Measure(number: Eager, unit: PhysicalUnit[?]) extends Renderable:
  /**
    * Whether this is a pure number, with no unit.
    */
  def isPure: Boolean = unit == Dimensionless

  /**
    * The unit's symbol, such as `m/s²`, or empty for a pure number.
    */
  def symbol: String = unit.symbol

  /**
    * This as Number's quantity, as a formula that refers to the cell takes it.
    */
  def quantity: Quantity[?] = new Quantity(number, unit)

  /**
    * The number as Number renders it, then its unit's symbol after a space, if it has one.
    */
  def render: String = if symbol.isEmpty then number.render else s"${number.render} $symbol"

  /**
    * This quantity in the units `units`, as Number's units grammar writes them (`ft/s²`), converted exactly where
    * the factor between them is exact.
    *
    * @return the quantity in those units, or why it can't be: Number doesn't read them, or they measure
    *         something else, as the end of "set to show in ft/s², but …".
    */
  def in(units: String): Either[String, Measure] =
    UnitsParser.parse(units) match {
      case Left(_) => Left(s"Number doesn't read $units as units")
      case Right(u) if u.dimensionWitness != unit.dimensionWitness => Left(s"it is in $symbol, which measures something else")
      case Right(u) => Measure.convert(quantity, u).collect { case Quantity(e: Eager, _) => Measure(e, u) }.toRight(s"it can't be converted from $symbol")
    }

object Measure:
  /**
    * A pure number, with no unit.
    */
  def pure(number: Eager): Measure = Measure(number, Dimensionless)

  // NOTE Quantity.in takes a unit of the quantity's own dimension, which a unit parsed from text isn't known to
  // have; Measure.in has checked that it has.
  private def convert[D <: Dimension](q: Quantity[D], u: PhysicalUnit[?]): Option[Quantity[D]] = q.in(u.asInstanceOf[PhysicalUnit[D]])
