package salsa.web

import org.scalajs.dom
import org.scalajs.dom.document

/** The subtle "pending" look of a top-bar dropdown whose chosen value has not been applied yet (BarSwitch): the value
  * is shown at once, a dashed yellow border says the dance switches at the next bar. It brings its own CSS, like the
  * instrument strip, so the shared style.css is not touched.
  */
object PendingSelectionView:
  val StyleId: String = "pending-selection-style"
  val ClassName: String = "pending"

  val Css: String =
    """.panel.topbar select.pending { border: 1px dashed #f5c542; box-shadow: 0 0 0 1px rgba(245, 197, 66, 0.35); color: #f5c542; }
      |""".stripMargin

  def injectCss(): Unit =
    if document.getElementById(StyleId) == null then
      val s = document.createElement("style")
      s.id = StyleId
      s.textContent = Css
      document.head.appendChild(s)

  /** Marks or unmarks a dropdown as pending. */
  def mark(select: dom.HTMLElement, pending: Boolean): Unit =
    injectCss()
    select.classList.toggle(ClassName, pending)
    if pending then select.setAttribute("data-pending", "true") else select.removeAttribute("data-pending")
