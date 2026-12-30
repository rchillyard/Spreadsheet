package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.Renderable
import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.dimensions.core.Dimensionless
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

object Measure:
  /**
    * A pure number, with no unit.
    */
  def pure(number: Eager): Measure = Measure(number, Dimensionless)
