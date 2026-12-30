package com.phasmidsoftware.spreadsheet

/**
  * The place in a formula where it fails to parse, as Number diagnoses it: a column, counted in characters as
  * the user sees them, so that a 𝛑, two UTF-16 units in a `String`, counts as one.
  */
object Fault:
  /**
    * The formula `input` split around the character at `column`: the text before it, the character itself
    * (empty if the column is at the end, where the formula ends too soon), and the text after it.
    */
  def split(input: String, column: Int): (String, String, String) =
    val start = offset(input, column)
    val end = if start < input.length then start + Character.charCount(input.codePointAt(start)) else start
    (input.substring(0, start), input.substring(start, end), input.substring(end))

  /**
    * The index in `input`, in UTF-16 units as a `String` counts them, of the character at `column`; the
    * length of `input` if the column is at its end or beyond.
    */
  def offset(input: String, column: Int): Int =
    var i = 0
    var c = 0
    while c < column && i < input.length do
      i += Character.charCount(input.codePointAt(i))
      c += 1
    i
