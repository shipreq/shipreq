package shipreq.webapp.client.project.feature.deletion

import org.scalajs.dom.html
import shipreq.webapp.base.test.TestState._
import shipreq.webapp.client.project.app.TestMarker

object DeletionFormObs {

  def option($: DomZipperJs): Option[DeletionFormObs] =
    $.findSelfOrChildWithAttribute(TestMarker.deletionForm.name)
      .map(new DeletionFormObs(_))
}

class DeletionFormObs($: DomZipperJs) {

  val reasonEditor: html.TextArea =
    $("textarea").domAsTextArea

  val deleteButton: html.Button =
    $("button:contains(Delete)").domAsButton

  val cancelButton: html.Button =
    $("button:contains(Cancel)").domAsButton
}
