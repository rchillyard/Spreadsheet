package com.phasmidsoftware.spreadsheet

import org.slf4j.{Logger, LoggerFactory}

import java.util.concurrent.ConcurrentHashMap

/**
  * The log of errors in cells: each time a cell's formula can't be parsed or evaluated, the cell's name, the
  * exception's class and message, and the formula.
  *
  * Every view of the sheet evaluates every cell again, so the same error would be logged on every request.
  * Instead, each one is logged once: a cell's error is logged again only if its formula or its message changes.
  */
object ErrorLog:
  private val logger: Logger = LoggerFactory.getLogger("com.phasmidsoftware.spreadsheet.errors")

  // The errors already logged, as (cell, input, message).
  private val logged = ConcurrentHashMap.newKeySet[(CellRef, String, String)]()

  /**
    * Log the exception `e`, raised by the formula `input` in the cell `ref`, unless it has been logged already.
    *
    * @param detail what to log in place of the exception's own message: a parse error's message is the formula
    *               with a caret line under it, which a one-line log says more briefly.
    * @return whether it was logged now.
    */
  def report(ref: CellRef, input: String, e: Throwable, detail: Option[String] = None): Boolean =
    val message = s"${e.getClass.getName}: ${detail.orElse(Option(e.getMessage)).getOrElse("(no message)")}"
    val isNew = logged.add((ref, input, message))
    if isNew then logger.warn(s"${ref.name}: $message (input: $input)")
    isNew

  /**
    * Whether an error has been logged for the formula `input` in the cell `ref`.
    */
  def hasLogged(ref: CellRef, input: String): Boolean =
    logged.stream().anyMatch { case (r, i, _) => r == ref && i == input }
