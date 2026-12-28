/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CsvSpec extends AnyFlatSpec with Matchers {

  behavior of "Csv.field"

  it should "leave a plain field alone" in {
    Csv.field("A1 * 2") shouldBe "A1 * 2"
    Csv.field("") shouldBe ""
  }
  it should "quote a field that needs it" in {
    Csv.field("a,b") shouldBe "\"a,b\""
    Csv.field("say \"hi\"") shouldBe "\"say \"\"hi\"\"\""
    Csv.field("a\nb") shouldBe "\"a\nb\""
    Csv.field("a\rb") shouldBe "\"a\rb\""
  }

  behavior of "Csv.write"

  it should "end every row with CRLF" in {
    Csv.write(Seq(Seq("1", "2"), Seq(), Seq("x"))) shouldBe "1,2\r\n\r\nx\r\n"
    Csv.write(Nil) shouldBe ""
  }

  behavior of "Csv.read"

  it should "read rows of fields" in {
    Csv.read("1,2,3\n4,5\n") shouldBe Right(Vector(Vector("1", "2", "3"), Vector("4", "5")))
  }
  it should "accept any line ending, and none at the end" in {
    Csv.read("a\r\nb\rc\nd") shouldBe Right(Vector(Vector("a"), Vector("b"), Vector("c"), Vector("d")))
  }
  it should "read empty fields and lines" in {
    Csv.read("") shouldBe Right(Vector())
    Csv.read("\n") shouldBe Right(Vector(Vector("")))
    Csv.read(",a,\n\nb") shouldBe Right(Vector(Vector("", "a", ""), Vector(""), Vector("b")))
  }
  it should "read quoted fields" in {
    Csv.read("\"a,b\",\"say \"\"hi\"\"\",\"\"\n") shouldBe Right(Vector(Vector("a,b", "say \"hi\"", "")))
    Csv.read("\"two\r\nlines\",x") shouldBe Right(Vector(Vector("two\r\nlines", "x")))
  }
  it should "ignore a byte-order mark" in {
    Csv.read("\uFEFFa,b") shouldBe Right(Vector(Vector("a", "b")))
  }
  it should "report a quoted field that is not closed" in {
    Csv.read("a\n\"b,c\n") shouldBe Left("line 2: a quoted field is not closed")
  }
  it should "report a character after a quoted field" in {
    Csv.read("\"a\nb\"c") shouldBe Left("line 2: unexpected character after a quoted field: 'c'")
  }
  it should "read back what it writes" in {
    val rows = Vector(Vector("1/3", "A1 * 2", ""), Vector("say \"hi\", then", "a\r\nb"), Vector(""))
    Csv.read(Csv.write(rows)) shouldBe Right(rows)
  }
}
