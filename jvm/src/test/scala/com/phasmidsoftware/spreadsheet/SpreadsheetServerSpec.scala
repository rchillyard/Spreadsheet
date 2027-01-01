/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, FormatUpdate, SheetView, WidthUpdate}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import zio.*
import zio.http.*
import zio.json.*

class SpreadsheetServerSpec extends AnyFlatSpec with Matchers {

  // A server for a fresh sheet, and what it last saved.
  private class Fixture:
    val saved: Ref[Option[Sheet]] = run(Ref.make(Option.empty[Sheet]))
    val sheet: Ref.Synchronized[Sheet] = run(Ref.Synchronized.make(Sheet.empty))
    val routes: Routes[Any, Response] = SpreadsheetServer.routes(sheet, s => saved.set(Some(s)))

    def send(request: Request): (Status, String) =
      run(routes.runZIO(request).flatMap(r => r.body.asString.map(r.status -> _)))

    def view(request: Request): SheetView =
      val (status, body) = send(request)
      status shouldBe Status.Ok
      body.fromJson[SheetView].fold(e => fail(e), identity)

  private def run[A](z: ZIO[Scope, Any, A]): A =
    Unsafe.unsafe(implicit u => Runtime.default.unsafe.run(ZIO.scoped(z).mapError(e => RuntimeException(e.toString))).getOrThrowFiberFailure())

  private def url(path: String): URL = URL.decode(s"/api/$path").toOption.get

  behavior of "SpreadsheetServer"

  it should "serve the UI, and tell the browser not to keep it" in {
    val f = Fixture()
    for path <- Seq("/", "/main.js", "/api/sheet") do
      val response = run(f.routes.runZIO(Request.get(URL.decode(path).toOption.get)))
      if path != "/main.js" then response.status shouldBe Status.Ok // main.js is there only once Scala.js has built it
      response.header(Header.CacheControl) shouldBe Some(Header.CacheControl.NoStore)
  }
  it should "set a cell, and save the sheet" in {
    val f = Fixture()
    val v = f.view(Request.put(url("cells/A1"), Body.fromString(CellUpdate("1/3").toJson)))
    v.cells.map(_.display) shouldBe List("⅓")
    run(f.saved.get).map(_.inputs) shouldBe Some(Map(CellRef("A1") -> "1/3"))
  }
  it should "apply a format to a range, and clear it" in {
    val f = Fixture()
    f.view(Request.put(url("cells/B2"), Body.fromString(CellUpdate("3/2").toJson)))
    val v = f.view(Request.post(url("formats"), Body.fromString(FormatUpdate(CellRange("B:B"), Format(style = Some(FractionStyle.Fraction))).toJson)))
    v.cells.map(_.display) shouldBe List("3/2")
    v.formatting.rules.map(_.range.name) shouldBe List("B:B")
    f.view(Request.delete(url("formats/B:B"))).cells.map(_.display) shouldBe List("1.5")
  }
  it should "set the width of a column, or of several" in {
    val f = Fixture()
    f.view(Request.put(url("columns/B/width"), Body.fromString(WidthUpdate(Some(10)).toJson))).formatting.widths shouldBe Map(Column("B") -> 10)
    val v = f.view(Request.put(url("columns/C:D/width"), Body.fromString(WidthUpdate(Some(6)).toJson)))
    v.formatting.widths shouldBe Map(Column("B") -> 10, Column("C") -> 6, Column("D") -> 6)
    f.view(Request.put(url("columns/B/width"), Body.fromString(WidthUpdate(None).toJson))).formatting.widths.keySet shouldBe Set(Column("C"), Column("D"))
  }
  it should "set the header rows and columns" in {
    val f = Fixture()
    f.view(Request.put(url("headers"), Body.fromString(SheetHeaders(2, 1).toJson))).formatting.headers shouldBe SheetHeaders(2, 1)
    run(f.saved.get).map(_.formatting.headers) shouldBe Some(SheetHeaders(2, 1))
    f.view(Request.put(url("headers"), Body.fromString(SheetHeaders.none.toJson))).formatting.headers shouldBe SheetHeaders.none
    f.send(Request.put(url("headers"), Body.fromString(SheetHeaders(SheetHeaders.max + 1, 0).toJson)))._1 shouldBe Status.BadRequest
    f.send(Request.put(url("headers"), Body.fromString("""{"rows":-1,"columns":0}""")))._1 shouldBe Status.BadRequest
  }
  it should "refuse a bad request" in {
    val f = Fixture()
    f.send(Request.put(url("cells/A0"), Body.fromString(CellUpdate("1").toJson)))._1 shouldBe Status.BadRequest
    f.send(Request.post(url("formats"), Body.fromString("""{"range":"A1:","format":{}}""")))._1 shouldBe Status.BadRequest
    f.send(Request.delete(url("formats/nonsense")))._1 shouldBe Status.BadRequest
    f.send(Request.put(url("columns/B2/width"), Body.fromString(WidthUpdate(Some(6)).toJson)))._1 shouldBe Status.BadRequest
    f.send(Request.put(url("columns/B/width"), Body.fromString(WidthUpdate(Some(0)).toJson)))._1 shouldBe Status.BadRequest
    run(f.saved.get) shouldBe None
  }
  it should "keep the sheet as it was if saving fails" in {
    val sheet = run(Ref.Synchronized.make(Sheet.empty))
    val routes = SpreadsheetServer.routes(sheet, _ => ZIO.fail(RuntimeException("disk full")))
    val status = run(routes.runZIO(Request.put(url("cells/A1"), Body.fromString(CellUpdate("1").toJson))).map(_.status))
    status shouldBe Status.InternalServerError
    run(sheet.get) shouldBe Sheet.empty
  }
}
