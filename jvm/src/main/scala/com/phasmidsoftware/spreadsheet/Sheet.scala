package com.phasmidsoftware.spreadsheet

import com.phasmidsoftware.number.algebra.core.CellReference
import com.phasmidsoftware.number.algebra.eager.{Eager, WholeNumber}
import com.phasmidsoftware.number.expression.expr.Sequence
import com.phasmidsoftware.number.top.{Quantity, QuantityFormulaParser}
import com.phasmidsoftware.spreadsheet.Api.{CellView, SheetView}

import scala.collection.mutable
import scala.util.{Failure, Success, Try}

/**
  * The server's spreadsheet: what the user typed into each non-empty cell.
  *
  * A cell holds a formula in Number's plain syntax, such as `1/3`, `pi/2`, `sqrt(2)` or `A1 * 2 + B3`.
  * A number in a formula can carry units, as in `9.810(5) m/s² * (16.50(5) s / (2*pi))^2`, which is in m: the
  * cell's value is then a quantity (see [[Measure]]), and a formula that refers to the cell takes its units.
  * Values are not stored: each time the sheet is viewed, every formula is parsed again and evaluated
  * against the others, so a change to one cell is seen by every cell that refers to it.
  *
  * An empty cell counts as 0, as in other spreadsheets.
  *
  * A cell whose input starts with an apostrophe holds text, as in other spreadsheets: `'Total` shows
  * `Total`. It has no value, so a formula that refers to it can't be evaluated.
  *
  * A cell can hold a sequence, such as `primes`, `convergents(pi)` or `take(A1, 5)` (see [[Sequences]]): it
  * shows its first terms. It has no single value, so arithmetic on it can't be evaluated, but a formula can take
  * terms from it, as `term(A1, 10)` does.
  *
  * A formula can name the sheet it is on, as in `Sheet1!A1`, which means the same as `A1`.
  *
  * @param name   the sheet's name, as a formula would write it before "!": a letter or underscore, then
  *               letters, digits and underscores.
  * @param inputs     the formula in each non-empty cell, trimmed.
  * @param formatting the formats applied to the cells, and the columns' widths.
  */
final case class Sheet private (name: String, inputs: Map[CellRef, String], formatting: Formatting):

  /**
    * This sheet with the cell `ref` set to `input`. A blank input clears the cell.
    */
  def updated(ref: CellRef, input: String): Sheet =
    val trimmed = input.trim
    copy(inputs = if trimmed.isEmpty then inputs - ref else inputs.updated(ref, trimmed))

  /**
    * This sheet with `format` applied to `range`.
    */
  def formatted(range: CellRange, format: Format): Sheet = copy(formatting = formatting.applied(range, format))

  /**
    * This sheet with the formats of `range` cleared.
    */
  def cleared(range: CellRange): Sheet = copy(formatting = formatting.cleared(range))

  /**
    * This sheet with the width of `column` set, or left to fit its contents.
    *
    * @throws IllegalArgumentException if the width is out of range.
    */
  def withWidth(column: Column, width: Option[Int]): Sheet = copy(formatting = formatting.withWidth(column, width))

  /**
    * This sheet with `headers` as its header rows and columns.
    *
    * @throws IllegalArgumentException if either is out of range.
    */
  def withHeaders(headers: SheetHeaders): Sheet = copy(formatting = formatting.withHeaders(headers))

  /**
    * This sheet with all of `formatting` in place of its own.
    */
  def withFormatting(formatting: Formatting): Sheet = copy(formatting = formatting)

  /**
    * The non-empty cells, in row then column order, as the browser shows them.
    */
  def view: SheetView =
    val calculation = Sheet.Calculation(name, inputs, formatting)
    val refs = (inputs.keySet ++ calculation.spilledCells).toList.sorted
    SheetView(name, refs.map(ref => calculation.cell(ref, inputs.getOrElse(ref, ""))), formatting)

  /**
    * One cell as the browser shows it.
    */
  def cell(ref: CellRef): CellView = Sheet.Calculation(name, inputs, formatting).cell(ref, inputs.getOrElse(ref, ""))

  /**
    * The text of each non-empty cell for an export (see [[Export]]): as it is shown, at full width whatever its
    * column's width, or as a plain decimal. Text is written without its apostrophe, and a cell with an error as
    * empty. A value with no plain decimal, or a sequence summarised in its cell, is written as it is shown.
    */
  def exported(values: Export.Values): Map[CellRef, String] =
    val unbounded = formatting.copy(widths = Map.empty)
    val calculation = Sheet.Calculation(name, inputs, unbounded)
    val cells = copy(formatting = unbounded).view.cells
    cells.flatMap { c =>
      CellRef.parse(c.ref).map { ref =>
        val number = values match {
          case Export.Values.Numbers if c.error.isEmpty && !Sheet.isText(c.input) =>
            calculation.value(ref).toOption.flatMap(m => Export.decimal(Display.number(m, unbounded.formatOf(ref))))
          case _ => None
        }
        ref -> (if c.error.isDefined then "" else number.getOrElse(c.display))
      }
    }.toMap

  /**
    * The cells that evaluate, for rendering as text with [[Spreadsheet]].
    */
  def spreadsheet: Spreadsheet =
    val calculation = Sheet.Calculation(name, inputs, formatting)
    val refs = (inputs.keySet ++ calculation.spilledCells).toSeq
    Spreadsheet(Elements(refs.flatMap(ref => calculation.value(ref).toOption.map((ref.row, ref.column) -> _)) *))

object Sheet:
  /**
    * The name of a sheet that hasn't been given one, as in other spreadsheets.
    */
  val defaultName: String = "Sheet1"

  val empty: Sheet = Sheet(defaultName, Map.empty, Formatting.empty)

  /**
    * An empty sheet with the given name.
    *
    * @throws IllegalArgumentException if `name` is not a valid sheet name.
    */
  def named(name: String): Sheet =
    require(isValidName(name), s"invalid sheet name: '$name'")
    Sheet(name, Map.empty, Formatting.empty)

  /**
    * Whether `name` can be written before "!" in a formula: a letter or underscore, then letters, digits
    * and underscores, as Number's CellReference reads it.
    */
  def isValidName(name: String): Boolean = CellReference.parse(s"$name!A1").exists(_.sheet.contains(name))

  /**
    * Parse and evaluate a formula that refers to no other cell.
    *
    * @return its value, or a message saying why it could not be parsed or evaluated.
    */
  def evaluate(input: String): Either[String, Measure] = Calculation(defaultName, Map.empty, Formatting.empty).evaluate(input)

  /**
    * What a cell holds once its formula is evaluated: a single value, or a sequence.
    */
  private enum Content:
    case Single(measure: Measure)
    // The sequence, and the quantity that a formula referring to the cell gets: the sequence's own expression.
    case Many(sequence: Sequence, quantity: Quantity[?])

  /**
    * Whether a cell's input is text rather than a formula: it starts with an apostrophe.
    */
  def isText(input: String): Boolean = input.startsWith("'")

  /**
    * The text that a text cell shows: its input without the apostrophe.
    */
  def text(input: String): String = input.drop(1)

  /**
    * One evaluation of every cell in a sheet.
    *
    * Each cell is evaluated at most once and its result kept, so a cell that many others refer to is not
    * evaluated again for each of them. A circular reference is caught as Number's `ExternalSpec` shows:
    * the resolver evaluates a cell while that cell is marked as being resolved, and answers `None` for a
    * cell that is already being resolved, so evaluation ends instead of going round the cycle.
    *
    * NOTE this holds mutable state, so use a new one for each view of the sheet, from one thread.
    *
    * @param name   the sheet's name, so that a reference such as `Sheet1!A1` to this sheet resolves.
    * @param inputs     the formula in each non-empty cell.
    * @param formatting how each cell is shown.
    */
  private class Calculation(name: String, inputs: Map[CellRef, String], formatting: Formatting):
    // The cells being resolved, innermost first: the chain of references that led to the current cell.
    private var resolving: List[CellRef] = Nil
    // For each cell found to be on a cycle, the cycle, starting from that cell.
    private val cycles = mutable.Map.empty[CellRef, List[CellRef]]
    private val results = mutable.Map.empty[CellRef, Either[String, Content]]
    // For each cell whose formula doesn't parse, the column of the fault, in characters from 0.
    private val faults = mutable.Map.empty[CellRef, Int]
    // For each formula being evaluated, innermost first, the references in it that have no value.
    private var unresolved: List[mutable.Set[CellReference]] = Nil
    private val parser = new QuantityFormulaParser(resolve)

    // For each cell that a sequence spills into, the cell holding the sequence and the index of the term (from 0;
    // the cell holding it has term 0). And, for each spill that stops short, the cell it stops at.
    //
    // A spill stops short of a cell that isn't empty, or that an earlier spill (in row then column order) has
    // taken, rather than covering it; and at the edge of the sheet, and the end of a finite sequence.
    //
    // Whether a cell holds a sequence is known only once its formula is evaluated, which can need the values of
    // other cells. So the spills are worked out when first needed, and while they are, an empty cell has no value:
    // it may be one that a sequence spills into.
    private var spills: Option[(Map[CellRef, (CellRef, Int)], Map[CellRef, CellRef])] = None
    private var findingSpills = false

    private def spilled: Map[CellRef, (CellRef, Int)] = spillsFound._1

    private def blocked: Map[CellRef, CellRef] = spillsFound._2

    private def spillsFound: (Map[CellRef, (CellRef, Int)], Map[CellRef, CellRef]) = spills.getOrElse {
      findingSpills = true
      val found = try findSpills finally findingSpills = false
      spills = Some(found)
      found
    }

    private def findSpills: (Map[CellRef, (CellRef, Int)], Map[CellRef, CellRef]) =
      inputs.keys.filter(isSpilling).toList.sorted.foldLeft((Map.empty[CellRef, (CellRef, Int)], Map.empty[CellRef, CellRef])) {
        case ((taken, stopped), anchor) =>
          val spill = formatting.formatOf(anchor).spill.getOrElse(Spill.Summary)
          val count = spill.count.getOrElse(1)
          val n = sequenceAt(anchor).fold(1)(_.terms.take(count).size)
          val cells = (1 until n).toList.map(i => (spill.offset(i), i)).collect {
            case ((dr, dc), i) if anchor.column.index + dc <= Column.size => CellRef(anchor.row + dr, Column(anchor.column.index + dc)) -> i
          }
          val free = cells.takeWhile((ref, _) => !inputs.contains(ref) && !taken.contains(ref))
          val stop = cells.drop(free.size).headOption.map(_._1)
          (taken ++ free.map((ref, i) => ref -> (anchor, i)), stopped ++ stop.map(anchor -> _))
      }

    def cell(ref: CellRef, input: String): CellView =
      val format = formatting.formatOf(ref)
      val width = formatting.widthOf(ref.column)
      def number(v: Measure, note: Option[String] = None, spilledFrom: Option[CellRef] = None): CellView =
        val shown = Display.shown(v, format, width)
        CellView(ref.name, input, shown.text, None, note.orElse(shown.note), Some(shown.unit), spilledFrom = spilledFrom.map(_.name), inNote = shown.inNote)
      if Sheet.isText(input) then CellView(ref.name, input, Sheet.text(input), None)
      else if input.isEmpty && spilled.contains(ref) then
        val (anchor, i) = spilled(ref)
        number(Measure.pure(term(anchor, i)), spilledFrom = Some(anchor))
      else content(ref) match {
        case Right(Content.Many(_, _)) if isSpilling(ref) =>
          number(Measure.pure(term(ref, 0)), blocked.get(ref).map(r => s"the sequence stops short of ${r.name}, which isn't empty"))
        case Right(Content.Many(sequence, _)) =>
          val terms = Sequences.terms(sequence, format)
          CellView(ref.name, input, Sequences.summary(terms, width), None, terms = Some(terms))
        case Right(Content.Single(v)) => number(v)
        case Left(e) => CellView(ref.name, input, "", Some(e), errorColumn = faults.get(ref))
      }

    /**
      * The cells that sequences spill into, other than the cells that hold them.
      */
    def spilledCells: Iterable[CellRef] = spilled.keys

    /**
      * The value of the cell `ref`: 0 if it is empty, its formula evaluated, or none if it holds text or a
      * sequence. A sequence that spills is one term to a cell: the cell that holds it has the first, and each
      * cell it spills into has its own.
      */
    def value(ref: CellRef): Either[String, Measure] =
      content(ref).flatMap {
        case Content.Single(v) => Right(v)
        case Content.Many(_, _) if isSpilling(ref) => Right(Measure.pure(term(ref, 0)))
        case Content.Many(_, _) => Left(s"${ref.name} holds a sequence")
      }

    // What the cell `ref` holds: 0 if it is empty, or its term if a sequence spills into it; or its formula evaluated.
    private def content(ref: CellRef): Either[String, Content] =
      results.get(ref) match {
        case Some(result) => result
        case None if findingSpills && !inputs.contains(ref) =>
          Left(s"${ref.name} may be in a sequence's spill, so a sequence that spills can't refer to it")
        case None =>
          val result = inputs.get(ref) match {
            case None => Right(Content.Single(Measure.pure(spilled.get(ref).fold(WholeNumber(0))((anchor, i) => term(anchor, i)))))
            case Some(input) if Sheet.isText(input) => Left(s"${ref.name} holds text")
            case Some(input) => evaluateAs(ref, input)
          }
          results.put(ref, result)
          result
      }

    // Whether the cell `ref` holds a sequence that its format spills, one term to a cell.
    private def isSpilling(ref: CellRef): Boolean =
      formatting.formatOf(ref).spill.flatMap(_.count).isDefined && sequenceAt(ref).isDefined

    // The sequence that the cell `ref` holds, if it holds one.
    private def sequenceAt(ref: CellRef): Option[Sequence] =
      if inputs.get(ref).forall(Sheet.isText) then None
      else content(ref).toOption.collect { case Content.Many(s, _) => s }

    // Term i (from 0) of the sequence that spills from `anchor`.
    private def term(anchor: CellRef, i: Int): Eager = sequenceAt(anchor).map(Sequences.numbers(_)(i)).getOrElse(WholeNumber(0))

    def evaluate(input: String): Either[String, Measure] = evaluate(None, input).flatMap {
      case Content.Single(v) => Right(v)
      case Content.Many(_, _) => Left(s"$input is a sequence, which has no single value")
    }

    // A cell's error is logged (see ErrorLog) with the exception's own message, if it is a root cause: not if
    // the cell only refers to a cell that can't be evaluated, which is logged in its place.
    //
    // A formula that doesn't parse is diagnosed by Number: its error is what is wrong, such as "unknown function
    // foo", and the column of the fault is kept for the browser to mark.
    //
    // Units are checked as the formula is parsed, so a parse can fail because a reference has no value, which
    // gives it no units: A1 + 1 m, where A1 has an error, would fail as adding a number to a length. Such a
    // failure is explained by the references with no value, as a failure to evaluate is.
    //
    // A formula whose value is a sequence, such as primes or take(A1, 5), is kept as the sequence: it has no single
    // value to materialize.
    private def evaluate(maybeRef: Option[CellRef], input: String): Either[String, Content] =
      def log(e: Throwable, detail: Option[String] = None): Unit = maybeRef.foreach(ErrorLog.report(_, input, e, detail))
      def failed(references: Set[CellReference], e: Throwable): String =
        val (explanation, isRootCause) = explain(maybeRef, references, e)
        if isRootCause then log(e)
        explanation
      val missing = mutable.Set.empty[CellReference]
      unresolved = missing :: unresolved
      try parser(input) match {
        case Failure(e) => parser.diagnose(input) match {
          case Some(d) =>
            maybeRef.foreach(faults.update(_, d.column))
            log(e, Some(s"${d.problem}, at column ${d.column + 1}"))
            Left(d.problem)
          case None => Left(failed(missing.toSet, e))
        }
        case Success(q) => Sequences.of(q) match {
          case Some(sequence) => Right(Content.Many(sequence, q))
          case None =>
            val x = Quantity.lazify(q.value)
            Try(Content.Single(Measure(x.materialize, q.unit))).toEither.left.map(failed(x.references, _))
        }
      }
      finally unresolved = unresolved.tail

    private def evaluateAs(ref: CellRef, input: String): Either[String, Content] =
      resolving = ref :: resolving
      try evaluate(Some(ref), input)
      finally resolving = resolving.tail

    // A reference resolves if it is to this sheet, either with no sheet name or with this sheet's name.
    // A reference to a cell that is already being resolved closes a cycle, so it has no value.
    //
    // A reference to a cell that holds a sequence resolves to the sequence, so that term(A1, 10) can take a term
    // from it; unless the sequence spills, when the cell holds its first term, as the cells below it hold the others.
    //
    // TEMPORARY: a reference to another sheet, such as Sheet2!A1, has no value, because the server holds only
    // one sheet. Once it holds several, this should look the reference up in the sheet it names.
    private def resolve(r: CellReference): Option[Quantity[?]] =
      val result =
        if !isLocal(r) then None
        else CellRef.parse(r.cell).flatMap { ref =>
          if resolving.contains(ref) then
            val cycle = resolving.reverse.dropWhile(_ != ref)
            cycle.indices.foreach(i => cycles(cycle(i)) = cycle.drop(i) ++ cycle.take(i))
            None
          else content(ref) match {
            case Right(Content.Many(_, q)) if !isSpilling(ref) => Some(q)
            case _ => value(ref).toOption.map(_.quantity)
          }
        }
      if result.isEmpty then unresolved.headOption.foreach(_ += r)
      result

    /**
      * Why a formula with these references could not be evaluated: the cell is on a cycle, it refers to a
      * cell that has an error, it refers to another sheet, or whatever Number said.
      *
      * @return the explanation, and whether the error starts here: false only if the cell refers to one that
      *         can't be evaluated.
      */
    //
    // A sequence is blamed only for arithmetic on it, where Number finds no single value; not for a failure of a
    // function that takes terms from it, such as term(A1, B1) where B1 is 0, which Number explains.
    private def explain(maybeRef: Option[CellRef], references: Set[CellReference], e: Throwable): (String, Boolean) =
      val local = references.filter(isLocal).flatMap(r => CellRef.parse(r.cell)).toList.sorted
      val text = local.filter(ref => inputs.get(ref).exists(Sheet.isText))
      val failed = local.filter(ref => results.get(ref).exists(_.isLeft) && !text.contains(ref))
      val sequences = local.filter(ref => results.get(ref).exists(_.exists(_.isInstanceOf[Content.Many])) && !isSpilling(ref))
      val arithmetic = Seq("logic error", "no single value").exists(message(e).contains)
      val held = (text ++ (if arithmetic || text.nonEmpty then sequences else Nil)).sorted
      val other = references.filterNot(isLocal).toList.sorted
      maybeRef.flatMap(cycles.get) match {
        case Some(cycle) => s"circular reference: ${(cycle :+ cycle.head).map(_.name).mkString(" → ")}" -> true
        case None if failed.nonEmpty => s"refers to ${failed.map(_.name).mkString(", ")}, which can't be evaluated" -> false
        case None if held.nonEmpty => s"refers to ${held.map(_.name).mkString(", ")}, which ${holds(held)}" -> true
        case None if other.nonEmpty => s"other sheets aren't supported yet: ${other.map(_.render).mkString(", ")}" -> true
        case None => message(e) -> true
      }

    private def isLocal(r: CellReference): Boolean = r.sheet.forall(_ == name)

    // What the cells `refs` hold instead of values, as the end of "refers to A1, B1, which …".
    private def holds(refs: List[CellRef]): String =
      val what = refs.map(ref => if inputs.get(ref).exists(Sheet.isText) then "text" else "a sequence").distinct
      (refs.size, what) match {
        case (1, List(w)) => s"holds $w"
        case (_, List("text")) => "hold text"
        case (_, List(_)) => "hold sequences"
        case _ => "hold text or sequences"
      }

    private def message(e: Throwable): String = Option(e.getMessage).getOrElse(e.toString)
