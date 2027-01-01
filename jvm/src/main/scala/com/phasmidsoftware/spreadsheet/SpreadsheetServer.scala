package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.spreadsheet.Api.{CellUpdate, FormatUpdate, SheetView, WidthUpdate}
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
  *  - `POST /api/formats` with a [[Api.FormatUpdate]] applies a format to a range of cells, saves the
  *    sheet, and returns it.
  *  - `DELETE /api/formats/A1:C5` clears the formats of a range, saves the sheet, and returns it.
  *  - `PUT /api/columns/B/width` with a [[Api.WidthUpdate]] sets column B's width, saves the sheet,
  *    and returns it. `PUT /api/columns/B:D/width` sets the width of B, C and D.
  *  - `PUT /api/headers` with a [[SheetHeaders]] sets how many rows and columns stay in view as the grid
  *    scrolls, saves the sheet, and returns it.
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
    // Change the sheet with f, save it if it changed, and return it.
    def change(f: Sheet => Sheet): Task[Response] =
      sheet.updateAndGetZIO { s =>
        val updated = f(s)
        if updated == s then ZIO.succeed(s) else save(updated).as(updated)
      }.map(s => json(s.view))

    // The body of the request as an A, or a bad request saying why it isn't one.
    def body[A: JsonDecoder](request: Request, what: String)(f: A => Task[Response]): Task[Response] =
      request.body.asString.map(_.fromJson[A]).flatMap {
        case Left(e) => ZIO.succeed(badRequest(s"invalid $what: $e"))
        case Right(a) => f(a)
      }

    // NOTE every response says not to keep it. The UI's files come from the classpath with a fixed date
    // (2010) and no other caching headers, so a browser guesses they won't change for a long time, and
    // goes on running the old main.js after the server is rebuilt. The sheet changes, too.
    (Routes(
      Method.GET / Root -> Handler.fromResource("public/index.html"),
      Method.GET / Api.prefix / "sheet" -> handler(sheet.get.map(s => json(s.view))),
      // The sheet's values as a CSV file to download: /api/export/shown or /api/export/numbers.
      Method.GET / Api.prefix / "export" / string("values") -> handler { (how: String, _: Request) =>
        Export.Values.parse(how) match {
          case None => ZIO.succeed(badRequest(s"invalid export: $how (shown or numbers)"))
          case Some(values) => sheet.get.map { s =>
            Response.text(Export.csv(s, values))
              .addHeader(Header.ContentType(MediaType.text.csv, charset = Some(java.nio.charset.StandardCharsets.UTF_8)))
              .addHeader(Header.ContentDisposition.attachment(Export.fileName(s.name, values)))
          }
        }
      },
      Method.PUT / Api.prefix / "cells" / string("ref") -> handler { (name: String, request: Request) =>
        CellRef.parse(name) match {
          case None => ZIO.succeed(badRequest(s"invalid cell name: $name"))
          case Some(ref) => body[CellUpdate](request, "cell update")(update => change(_.updated(ref, update.input)))
        }
      },
      Method.POST / Api.prefix / "formats" -> handler { (request: Request) =>
        body[FormatUpdate](request, "format update")(update => change(_.formatted(update.range, update.format)))
      },
      Method.DELETE / Api.prefix / "formats" / string("range") -> handler { (name: String, _: Request) =>
        CellRange.parse(name) match {
          case None => ZIO.succeed(badRequest(s"invalid range: $name"))
          case Some(range) => change(_.cleared(range))
        }
      },
      Method.PUT / Api.prefix / "columns" / string("columns") / "width" -> handler { (name: String, request: Request) =>
        val columns = Column.parse(name).map(Seq(_)).orElse(CellRange.parse(name).flatMap(_.wholeColumns))
        columns match {
          case None => ZIO.succeed(badRequest(s"invalid column or columns: $name"))
          case Some(cs) =>
            body[WidthUpdate](request, "width update") {
              case WidthUpdate(Some(w)) if w < 1 || w > Formatting.maxWidth =>
                ZIO.succeed(badRequest(s"column width must be 1 to ${Formatting.maxWidth}: $w"))
              case WidthUpdate(width) => change(s => cs.foldLeft(s)(_.withWidth(_, width)))
            }
        }
      },
      // NOTE the codec refuses headers out of range, so the body is a bad request rather than a failure.
      Method.PUT / Api.prefix / "headers" -> handler { (request: Request) =>
        body[SheetHeaders](request, "headers")(headers => change(_.withHeaders(headers)))
      }
    ).handleError(e => Response.internalServerError(Option(e.getMessage).getOrElse(e.toString))) ++
      Routes.serveResources(Path.empty, "public")) @@ Middleware.addHeader(Header.CacheControl.NoStore)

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
