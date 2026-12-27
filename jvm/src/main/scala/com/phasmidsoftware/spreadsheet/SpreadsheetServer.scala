package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, SheetView}
import zio.*
import zio.http.*
import zio.json.*

/**
  * The spreadsheet server. It holds one spreadsheet in memory, evaluates cells with Number,
  * and serves the browser UI.
  *
  *  - `GET /` serves the UI (index.html, then main.js).
  *  - `GET /api/sheet` returns the whole sheet as a [[Api.SheetView]].
  *  - `PUT /api/cells/A1` with a [[Api.CellUpdate]] sets cell A1 and returns the whole sheet.
  *
  * It listens on port 8080, or on `$PORT` if that is set.
  */
object SpreadsheetServer extends ZIOAppDefault:

  def routes(sheet: Ref[Sheet]): Routes[Any, Response] =
    Routes(
      Method.GET / Root -> Handler.fromResource("public/index.html"),
      Method.GET / Api.prefix / "sheet" -> handler(sheet.get.map(s => json(s.view))),
      Method.PUT / Api.prefix / "cells" / string("ref") -> handler { (name: String, request: Request) =>
        CellRef.parse(name) match {
          case None => ZIO.succeed(badRequest(s"invalid cell name: $name"))
          case Some(ref) =>
            request.body.asString.map(_.fromJson[CellUpdate]).flatMap {
              case Left(e) => ZIO.succeed(badRequest(s"invalid cell update: $e"))
              case Right(update) => sheet.updateAndGet(_.updated(ref, update.input)).map(s => json(s.view))
            }
        }
      }
    ).handleError(e => Response.internalServerError(Option(e.getMessage).getOrElse(e.toString))) ++
      Routes.serveResources(Path.empty, "public")

  private def json(view: SheetView): Response = Response.json(view.toJson)

  private def badRequest(message: String): Response = Response.text(message).status(Status.BadRequest)

  private val port: Int = sys.env.get("PORT").flatMap(_.toIntOption).getOrElse(8080)

  def run: ZIO[Any, Throwable, Nothing] =
    for
      sheet <- Ref.make(Sheet.empty)
      _ <- Console.printLine(s"Spreadsheet server on http://localhost:$port")
      nothing <- Server.serve(routes(sheet)).provide(Server.defaultWithPort(port))
    yield nothing
