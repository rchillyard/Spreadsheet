package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, SheetView}
import zio.*
import zio.http.*
import zio.json.*

import java.nio.file.Paths

/**
  * The spreadsheet server. It holds one spreadsheet, kept in a CSV file (see [[SheetFile]]),
  * evaluates cells with Number, and serves the browser UI.
  *
  *  - `GET /` serves the UI (index.html, then main.js).
  *  - `GET /api/sheet` returns the whole sheet as a [[Api.SheetView]].
  *  - `PUT /api/cells/A1` with a [[Api.CellUpdate]] sets cell A1, saves the sheet, and returns it.
  *
  * The file is the first command-line argument, or `$SHEET_FILE`, or `sheet.csv`. The server reads it
  * when it starts, if it exists, and writes it after every change. If the file can't be read, the
  * server does not start, so that it never overwrites a file it did not understand.
  *
  * It listens on port 8080, or on `$PORT` if that is set.
  */
object SpreadsheetServer extends ZIOAppDefault:

  /**
    * The routes, for a sheet that `save` writes after every change.
    *
    * A change is kept only if `save` succeeds; otherwise the request fails and the sheet stays as it was.
    */
  def routes(sheet: Ref.Synchronized[Sheet], save: Sheet => Task[Unit] = _ => ZIO.unit): Routes[Any, Response] =
    Routes(
      Method.GET / Root -> Handler.fromResource("public/index.html"),
      Method.GET / Api.prefix / "sheet" -> handler(sheet.get.map(s => json(s.view))),
      Method.PUT / Api.prefix / "cells" / string("ref") -> handler { (name: String, request: Request) =>
        CellRef.parse(name) match {
          case None => ZIO.succeed(badRequest(s"invalid cell name: $name"))
          case Some(ref) =>
            request.body.asString.map(_.fromJson[CellUpdate]).flatMap {
              case Left(e) => ZIO.succeed(badRequest(s"invalid cell update: $e"))
              case Right(update) =>
                sheet.updateAndGetZIO { s =>
                  val updated = s.updated(ref, update.input)
                  if updated == s then ZIO.succeed(s) else save(updated).as(updated)
                }.map(s => json(s.view))
            }
        }
      }
    ).handleError(e => Response.internalServerError(Option(e.getMessage).getOrElse(e.toString))) ++
      Routes.serveResources(Path.empty, "public")

  private def json(view: SheetView): Response = Response.json(view.toJson)

  private def badRequest(message: String): Response = Response.text(message).status(Status.BadRequest)

  private val port: Int = sys.env.get("PORT").flatMap(_.toIntOption).getOrElse(8080)

  def run: ZIO[ZIOAppArgs, Throwable, Nothing] =
    for
      args <- getArgs
      path = Paths.get(args.headOption.orElse(sys.env.get("SHEET_FILE")).getOrElse("sheet.csv")).toAbsolutePath
      loaded <- ZIO.fromEither(SheetFile.load(path)).mapError(RuntimeException(_))
      sheet <- Ref.Synchronized.make(loaded)
      _ <- Console.printLine(s"Sheet '${loaded.name}' (${loaded.inputs.size} cells) in $path")
      _ <- Console.printLine(s"Spreadsheet server on http://localhost:$port")
      nothing <- Server.serve(routes(sheet, s => ZIO.fromTry(SheetFile.save(s, path)))).provide(Server.defaultWithPort(port))
    yield nothing
