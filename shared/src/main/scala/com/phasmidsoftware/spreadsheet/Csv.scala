package com.phasmidsoftware.spreadsheet

/**
  * Comma-separated values, as RFC 4180 describes them.
  *
  * A field is quoted when it holds a comma, a quote, a carriage return or a newline, and a quote
  * inside a quoted field is doubled. Reading accepts LF, CRLF or CR line endings, ignores a UTF-8
  * byte-order mark at the start and a line ending at the end, and gives every row as many fields as
  * the line held, so rows can differ in length.
  */
object Csv:

  /**
    * The rows as CSV text, each ending with CRLF, as RFC 4180 has it.
    */
  def write(rows: Seq[Seq[String]]): String =
    rows.map(_.map(field).mkString(",") + "\r\n").mkString

  /**
    * One field, quoted if it needs to be.
    */
  def field(s: String): String =
    if s.exists(c => c == ',' || c == '"' || c == '\n' || c == '\r') then "\"" + s.replace("\"", "\"\"") + "\""
    else s

  /**
    * The rows of CSV text.
    *
    * Empty text has no rows; an empty line is a row with one empty field.
    *
    * @return the rows, or a message saying where the text is not valid CSV.
    */
  def read(text: String): Either[String, Vector[Vector[String]]] =
    val s = text.stripPrefix("\uFEFF")
    val rows = Vector.newBuilder[Vector[String]]
    val fields = Vector.newBuilder[String]
    val current = new StringBuilder
    var line = 1
    var i = 0
    var error: Option[String] = None

    def endField(): Unit =
      fields += current.toString
      current.clear()

    def endRow(): Unit =
      endField()
      rows += fields.result()
      fields.clear()
      line += 1

    // i is at a line ending: step past it, treating CRLF as one.
    def skipLineEnding(): Unit =
      if s(i) == '\r' && i + 1 < s.length && s(i + 1) == '\n' then i += 2 else i += 1

    while error.isEmpty && i < s.length do
      s(i) match
        case '"' if current.isEmpty =>
          val start = line
          i += 1
          var closed = false
          while !closed && i < s.length do
            s(i) match
              case '"' if i + 1 < s.length && s(i + 1) == '"' => current += '"'; i += 2
              case '"' => closed = true; i += 1
              case c =>
                if c == '\n' || (c == '\r' && !(i + 1 < s.length && s(i + 1) == '\n')) then line += 1
                current += c; i += 1
          if !closed then error = Some(s"line $start: a quoted field is not closed")
          else if i < s.length && s(i) != ',' && s(i) != '\n' && s(i) != '\r' then
            error = Some(s"line $line: unexpected character after a quoted field: '${s(i)}'")
          else if i == s.length then endRow()
        case ',' =>
          endField(); i += 1
          if i == s.length then endRow()
        case '\n' | '\r' =>
          skipLineEnding(); endRow()
        case c =>
          current += c; i += 1
          if i == s.length then endRow()

    error.toLeft(rows.result())
