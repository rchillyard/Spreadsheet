package com.phasmidsoftware.spreadsheet

import zio.json.{DeriveJsonCodec, JsonCodec}

/**
  * The messages exchanged between the browser and the spreadsheet server, as JSON.
  *
  * Cells are named as in a spreadsheet ("A1"), so the browser never needs Number.
  */
object Api:
  /**
    * The base path of the server's API.
    */
  val prefix: String = "api"

  /**
    * One non-empty cell, as the browser shows it.
    *
    * @param ref     the cell's name, e.g. "A1".
    * @param input   what the user typed, e.g. "pi/2" or "A1 * 2".
    * @param display the value as Number renders it, e.g. "½𝛑", or empty if `error` is set.
    * @param error   why `input` could not be parsed, if it could not.
    * @param note    why the value is shown otherwise than its format asks, if it is: for example, a value
    *                that is not an angle, in a cell to be shown in degrees.
    * @param unit    the unit the value is shown in, if it has a value: the one its format sets, or, if that
    *                sets none, the value's own (radians for an angle, none for a number). The browser can't
    *                tell an angle from a number, so the format bar shows this.
    * @param terms   if the cell holds a sequence, such as the primes, its first terms, each shown in the cell's
    *                format. Then `display` is a summary of them (`2, 3, 5, 7, …`) that fits the column's width,
    *                or a modest width if the column has none; the browser shows as many as fit the cell. A
    *                sequence that spills (see [[Spill]]) has none: its cell shows its first term.
    * @param spilledFrom if a sequence spills into this cell, which is otherwise empty, the cell that holds the
    *                    sequence. Then `display` is the term that falls here, and `input` is empty.
    * @param inNote  why the value isn't shown in the units its format's `in` gives, if it isn't: they aren't
    *                units Number reads, they measure something else, or the value has no units.
    * @param errorColumn if the formula doesn't parse, where the fault is: its column, in characters from 0 (a 𝛑
    *                counts as one), so that the browser can mark it. Then `error` says what the fault is.
    */
  final case class CellView(ref: String, input: String, display: String, error: Option[String], note: Option[String] = None, unit: Option[DisplayUnit] = None, terms: Option[Terms] = None, spilledFrom: Option[String] = None, inNote: Option[String] = None, errorColumn: Option[Int] = None)

  object CellView:
    given JsonCodec[CellView] = DeriveJsonCodec.gen

  /**
    * The first terms of a sequence, enough to fill the widest column.
    *
    * @param shown the terms, each as the cell's format shows a number.
    * @param more  whether the sequence has more terms than these.
    */
  final case class Terms(shown: List[String], more: Boolean):
    /**
      * The first `n` terms, separated by commas, ending with "…" if there are more.
      */
    def summary(n: Int): String = shown.take(n).mkString(", ") + (if more || n < shown.size then ", …" else "")

  object Terms:
    given JsonCodec[Terms] = DeriveJsonCodec.gen

  /**
    * The whole spreadsheet: its name, its non-empty cells (and the cells sequences spill into) in row then column order, and its formats
    * and column widths.
    *
    * Each cell's `display` already has its format and its column's width applied.
    */
  final case class SheetView(name: String, cells: List[CellView], formatting: Formatting = Formatting.empty)

  object SheetView:
    given JsonCodec[SheetView] = DeriveJsonCodec.gen

  /**
    * A request to set one cell's input. An empty (or blank) input clears the cell.
    */
  final case class CellUpdate(input: String)

  object CellUpdate:
    given JsonCodec[CellUpdate] = DeriveJsonCodec.gen

  /**
    * A request to apply a format to a range of cells. The settings it leaves unset are not changed.
    */
  final case class FormatUpdate(range: CellRange, format: Format)

  object FormatUpdate:
    given JsonCodec[FormatUpdate] = DeriveJsonCodec.gen

  /**
    * A request to set a column's width, in characters, or, for `None`, to let it fit its contents.
    */
  final case class WidthUpdate(width: Option[Int])

  object WidthUpdate:
    given JsonCodec[WidthUpdate] = DeriveJsonCodec.gen
