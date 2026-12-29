/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

class SheetFileSpec extends AnyFlatSpec with Matchers {

  private def sheet(name: String, cells: (String, String)*): Sheet =
    cells.foldLeft(Sheet.named(name)) { case (s, (ref, input)) => s.updated(CellRef(ref), input) }

  behavior of "SheetFile.toCsv"

  it should "write an empty sheet as nothing" in {
    SheetFile.toCsv(Sheet.empty) shouldBe ""
  }
  it should "write the inputs as a grid from A1, without trailing empty fields" in {
    val s = sheet("budget", "A1" -> "1/3", "C1" -> "A1 * 2", "B3" -> "sqrt(2), say")
    SheetFile.toCsv(s) shouldBe "1/3,,A1 * 2\r\n\r\n,\"sqrt(2), say\"\r\n"
  }

  behavior of "SheetFile.fromCsv"

  it should "read the inputs back" in {
    val s = sheet("budget", "A1" -> "1/3", "C1" -> "A1 * 2", "B3" -> "sqrt(2), say", "AA2" -> "pi")
    SheetFile.fromCsv("budget", SheetFile.toCsv(s)) shouldBe Right(s)
  }
  it should "keep the formulas, not their values" in {
    SheetFile.fromCsv("Sheet1", "1/3,A1 * 3\n").map(_.cell(CellRef("B1")).input) shouldBe Right("A1 * 3")
  }
  it should "skip blank fields" in {
    SheetFile.fromCsv("Sheet1", " ,1\n\n , \n").map(_.inputs) shouldBe Right(Map(CellRef("B1") -> "1"))
  }
  it should "report CSV it can't read" in {
    SheetFile.fromCsv("Sheet1", "\"1/3") shouldBe Left("line 1: a quoted field is not closed")
  }
  it should "report a row with more fields than a sheet has columns" in {
    SheetFile.fromCsv("Sheet1", "1\n" + "," * Column.size + "\n") shouldBe Left("line 2: 703 fields, but a sheet has only 702 columns")
  }

  behavior of "SheetFile.nameFor"

  it should "name the sheet after the file" in {
    SheetFile.nameFor(Paths.get("/tmp/budget.csv")) shouldBe "budget"
    SheetFile.nameFor(Paths.get("Q3_2026.csv")) shouldBe "Q3_2026"
  }
  it should "fall back to Sheet1 when the file's name won't do" in {
    SheetFile.nameFor(Paths.get("my budget.csv")) shouldBe "Sheet1"
    SheetFile.nameFor(Paths.get("2026.csv")) shouldBe "Sheet1"
  }

  behavior of "the showcase"

  it should "load, and every cell in it evaluate" in {
    val s = SheetFile.load(Paths.get("examples/showcase.csv")).fold(e => fail(e), identity)
    s.name shouldBe "showcase"
    s.formatting.widthOf(Column("C")) shouldBe Some(22)
    s.view.cells.filter(_.error.isDefined) shouldBe Nil
    s.view.cells.filterNot(_.input.startsWith("'")).filter(_.display.contains('≈')).map(_.ref).filter(_.startsWith("B")) shouldBe Nil
  }

  behavior of "SheetFile.load and save"

  private def withDirectory[T](f: Path => T): T =
    val directory = Files.createTempDirectory("SheetFileSpec")
    try f(directory)
    finally Files.walk(directory).iterator().asScala.toList.reverse.foreach(Files.delete)

  it should "load an empty sheet, named after the file, when there is no file" in withDirectory { d =>
    SheetFile.load(d.resolve("budget.csv")) shouldBe Right(Sheet.named("budget"))
  }
  it should "save a sheet and load it again" in withDirectory { d =>
    val path = d.resolve("budget.csv")
    val s = sheet("budget", "A1" -> "1/3", "B1" -> "budget!A1 * 3")
    SheetFile.save(s, path).isSuccess shouldBe true
    SheetFile.load(path) shouldBe Right(s)
    SheetFile.save(s.updated(CellRef("A1"), ""), path).isSuccess shouldBe true
    Files.readString(path, UTF_8) shouldBe ",budget!A1 * 3\r\n"
    Files.list(d).iterator().asScala.toList shouldBe List(path)
  }
  it should "keep the formats beside the CSV, and remove them when there are none" in withDirectory { d =>
    val path = d.resolve("budget.csv")
    val formatPath = d.resolve("budget.format.json")
    SheetFile.formatPathFor(path) shouldBe formatPath
    val s = sheet("budget", "A1" -> "22/7").formatted(CellRange("A:A"), Format(decimal = Some(true))).withWidth(Column("A"), Some(8))
    SheetFile.save(s, path).isSuccess shouldBe true
    Files.exists(formatPath) shouldBe true
    SheetFile.load(path) shouldBe Right(s)
    SheetFile.load(path).map(_.cell(CellRef("A1")).display) shouldBe Right("3.14286*")
    SheetFile.save(s.withFormatting(Formatting.empty), path).isSuccess shouldBe true
    Files.exists(formatPath) shouldBe false
  }
  it should "report a formats file it can't read" in withDirectory { d =>
    Files.writeString(d.resolve("budget.format.json"), """{"rules":[{"range":"A1:","format":{}}],"widths":{}}""", UTF_8)
    SheetFile.load(d.resolve("budget.csv")).left.map(_.contains("budget.format.json")) shouldBe Left(true)
  }
  it should "report a file it can't read" in withDirectory { d =>
    val path = d.resolve("bad.csv")
    Files.writeString(path, "\"1/3", UTF_8)
    SheetFile.load(path) shouldBe Left(s"$path: line 1: a quoted field is not closed")
  }
}
