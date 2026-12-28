package com.phasmidsoftware.spreadsheet

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.util.Try

/**
  * A [[Sheet]] kept in a CSV file.
  *
  * The file holds what was typed into each cell, such as `1/3` or `A1 * 2`, not the values, so that a
  * sheet reads back exactly as it was. Row 1 of the sheet is the first line of the file, and column A
  * is its first field. Another spreadsheet can open the file, but it will see the formulas as text.
  *
  * The sheet takes its name from the file, so `budget.csv` holds the sheet `budget`, and its formulas
  * can refer to `budget!A1`. A file whose name is not a valid sheet name holds [[Sheet.defaultName]].
  */
object SheetFile:

  /**
    * The sheet as CSV: a grid from A1 to its last non-empty row and column.
    */
  def toCsv(sheet: Sheet): String =
    if sheet.inputs.isEmpty then ""
    else
      val rows = sheet.inputs.keys.map(_.row).max
      val columns = sheet.inputs.keys.map(_.column.index).max
      Csv.write(
        for r <- 1 to rows yield
          val row = for c <- 1 to columns yield sheet.inputs.getOrElse(CellRef(r, Column(c)), "")
          row.reverse.dropWhile(_.isEmpty).reverse
      )

  /**
    * The sheet called `name` that the CSV text holds. Blank fields are empty cells.
    *
    * @return the sheet, or a message saying why the text could not be read.
    */
  def fromCsv(name: String, text: String): Either[String, Sheet] =
    Csv.read(text).flatMap { rows =>
      rows.zipWithIndex.find(_._1.length > Column.size) match
        case Some((row, i)) => Left(s"line ${i + 1}: ${row.length} fields, but a sheet has only ${Column.size} columns")
        case None =>
          Right(
            (for
              (row, i) <- rows.zipWithIndex
              (input, j) <- row.zipWithIndex
            yield CellRef(i + 1, Column(j + 1)) -> input).foldLeft(Sheet.named(name)) { case (sheet, (ref, input)) => sheet.updated(ref, input) }
          )
    }

  /**
    * The name of the sheet in the file at `path`: the file's name without its extension, if that is a
    * valid sheet name, otherwise [[Sheet.defaultName]].
    */
  def nameFor(path: Path): String =
    val base = Option(path.getFileName).map(_.toString.replaceFirst("""\.[^.]*$""", "")).getOrElse("")
    if Sheet.isValidName(base) then base else Sheet.defaultName

  /**
    * The sheet in the file at `path`, or an empty sheet if there is no such file.
    *
    * @return the sheet, or a message saying why the file could not be read.
    */
  def load(path: Path): Either[String, Sheet] =
    if !Files.exists(path) then Right(Sheet.named(nameFor(path)))
    else
      Try(Files.readString(path, UTF_8)).toEither.left.map(e => s"can't read $path: ${e.getMessage}")
        .flatMap(text => fromCsv(nameFor(path), text).left.map(e => s"$path: $e"))

  /**
    * Write the sheet to the file at `path`, replacing what was there.
    *
    * It writes a temporary file beside it and then moves that into place, so a failure part way through
    * leaves the old file whole.
    */
  def save(sheet: Sheet, path: Path): Try[Unit] = Try {
    val absolute = path.toAbsolutePath
    val temporary = Files.createTempFile(absolute.getParent, s".${absolute.getFileName}", ".tmp")
    try
      Files.writeString(temporary, toCsv(sheet), UTF_8)
      Files.move(temporary, absolute, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(temporary)
    ()
  }
