// Spreadsheet: a spreadsheet whose cells are evaluated exactly with Number.
//
//  - shared: cell names (Column, CellRef) and the JSON messages, compiled for both the JVM and Scala.js;
//  - jvm: the server, which holds the spreadsheet and evaluates cells with Number;
//  - js: the browser UI, written with Laminar.
//
// Run it with `sbt spreadsheetJVM/run` and open http://localhost:8080.

import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / organization := "com.phasmidsoftware"

ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.9.0" // the current LTS

ThisBuild / scalacOptions ++= Seq("-encoding", "UTF-8", "-unchecked", "-deprecation")

// Cell references need Number 1.15.3 or later (#1037); 1.15.4 keeps (1 + x) * (x - 1) exact for x = √3 (#1047).
val numberVersion = "1.15.6-SNAPSHOT"
val zioHttpVersion = "3.12.1"
val zioJsonVersion = "1.1.3"
val laminarVersion = "17.2.1"
val scalaTestVersion = "3.2.20"
val logbackClassicVersion = "1.6.10"

lazy val root = (project in file("."))
  .aggregate(spreadsheetJVM, spreadsheetJS)
  .settings(
    name := "Spreadsheet",
    publish / skip := true
  )

lazy val spreadsheet = crossProject(JSPlatform, JVMPlatform)
  .crossType(CrossType.Full)
  .in(file("."))
  .settings(
    name := "spreadsheet",
    libraryDependencies ++= Seq(
      "dev.zio" %%% "zio-json" % zioJsonVersion,
      "org.scalatest" %%% "scalatest" % scalaTestVersion % Test
    )
  )
  .jvmSettings(
    libraryDependencies ++= Seq(
      "com.phasmidsoftware" %% "number" % numberVersion,
      "dev.zio" %% "zio-http" % zioHttpVersion,
      "ch.qos.logback" % "logback-classic" % logbackClassicVersion
    ),
    run / fork := true,
    // Run from the repository root, so that a relative sheet file such as sheet.csv is found there.
    run / baseDirectory := (ThisBuild / baseDirectory).value
  )
  .jsSettings(
    libraryDependencies += "com.raquo" %%% "laminar" % laminarVersion,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule).withModuleSplitStyle(ModuleSplitStyle.FewestModules))
  )

lazy val spreadsheetJS = spreadsheet.js

// The server serves the browser UI as static resources: index.html from its own resources, and the
// JavaScript that Scala.js links from spreadsheetJS, copied under "public".
lazy val spreadsheetJVM = spreadsheet.jvm
  .settings(
    Compile / resourceGenerators += Def.task {
      val _ = (spreadsheetJS / Compile / fastLinkJS).value
      val linked = (spreadsheetJS / Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value
      val public = (Compile / resourceManaged).value / "public"
      IO.listFiles(linked).filter(_.isFile).toSeq.map { f =>
        val copy = public / f.getName
        IO.copyFile(f, copy)
        copy
      }
    }.taskValue
  )
