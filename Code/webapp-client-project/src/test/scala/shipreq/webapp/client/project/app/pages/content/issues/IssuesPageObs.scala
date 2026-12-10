package shipreq.webapp.client.project.app.pages.content.issues

import org.scalajs.dom.html
import shipreq.webapp.base.feature.tablenav.{VirtualLoc, VirtualTable}
import shipreq.webapp.base.test.TestState._
import shipreq.webapp.client.project.app.Style
import shipreq.webapp.client.project.test.TestGlobal

object IssuesPageObs {
  val SummaryRegex = ".*Showing (\\d+) issue.*".r

  val columnIndex: Column => Int = {
    case Column.IssueCategory => 0
    case Column.IssueClass    => 1
    case Column.Id            => 2
    case Column.Title         => 3
    case Column.FieldName     => 4
    case Column.FieldEditor   => 5
    case Column.Actions       => 6
  }

  final class Cell($: DomZipperJs) {
    private val td = $.domAs[html.TableCell]
    val rowSpan    = td.rowSpan
    val text       = {
      val raw = td.textContent.replace('\n', ' ').trim
      // Re-insert space between base text and rowspan count that textContent omits but innerText/PhantomJS included.
      if (raw.contains("(") && raw.endsWith(")") && !raw.contains(" ("))
        raw.replace("(", " (")
      else
        raw
    }
    val editor  = new OptionalEditorObs($)
    val preview = $.collect01(".ui.segments.raised").doms
    val actions = $.collect0n("button").map(new Action(_))
  }

  final class Action($: DomZipperJs) {
    val label = $.textContent
    val dom   = $.prepare(_.domAsButton)
  }
}

final class IssuesPageObs($: DomZipperJs, val global: TestGlobal.Obs) {
  import IssuesPageObs._

  val editables = $.editables0n.doms

  private val tbodyZipper = $.child("table").child("tbody")
  private val tbody       = tbodyZipper.domAsHtml

  private val vtable = VirtualTable.from($.child("table").domAs[html.Table])

  val rowCount = {
    val c = tbody.childElementCount
    if (c == 1 && tbodyZipper.exists(".ui.message"))
      0
    else
      c
  }

  val colCount = if (rowCount == 0) 0 else tbody.firstChild.childNodes.length

  private val cells: Vector[Vector[Option[Cell]]] =
    Vector.tabulate(rowCount) { r =>
      Vector.tabulate(colCount) { c =>
        val loc = VirtualLoc(1, r, c, None)
        Option.when(vtable.isRootCell(loc))(new Cell(DomZipperJs(vtable.cellAt(loc).getOrThrow())))
      }
    }

  def apply(r: Int): RowObs = new RowObs(r)
  final class RowObs(r: Int) {
    private val row = cells(r)

    def apply(idx: Int): Cell =
      row(if (idx < 0) colCount + idx else idx)
        .getOrElse(sys.error(s"No root cell @ ($r,$idx)"))

    def apply(col: Column): Cell =
      this(columnIndex(col))
  }

  def columnTexts(c: Column): List[Option[String]] =
    List.tabulate(rowCount)(r => cells(r)(columnIndex(c)).map(_.text))

  // ===================================================================================================================

  val filter = new Filter
  final class Filter {
    private val root = $(Style.issues.pageRow2.selector).child("div", 2 of 2)

    private val f = root("input:text")
    val dom   = f.prepare(_.domAsInput)
    val value = f.value
  }

  // ===================================================================================================================

  val newForm = new NewForm
  final class NewForm {
    private val root = $(Style.issues.newIssueCont.selector)

    val button = root("button").prepare(_.domAsButton)

    val editor = new OptionalEditorObs(root)
  }

  // ===================================================================================================================

  val summary = new Summary
  final class Summary {
    private val root = $(Style.issues.pageRow1.selector).child("div", 2 of 2)

    val text = root.textContent

    val totalIssues: Option[Int] =
      text match {
        case SummaryRegex(d) => Some(d.toInt)
        case _               => None
      }
  }
}
