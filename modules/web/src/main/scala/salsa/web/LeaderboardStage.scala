package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.dsl.Foot
import salsa.engine.{LeaderboardLayout, LeaderboardRow, LeaderboardRowEdit, LeaderboardRowKey, LeaderboardRuleStatus, LeaderboardTable}
import salsa.web.three.*
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.Dynamic.literal

/** 3D "Leaderboard" whiteboard wall to the left of the Video Wall plus an interactive editable table overlay when the
  * Leaderboard camera preset is active. Renders the Leader-only step & exception table onto a high-DPI 2D canvas
  * texture so the whiteboard is always legible in 3D, and lets the user freely discover/enter new step categories
  * (text input + datalist suggestions), change foot, toggle exceptions, and add notes.
  */
final class LeaderboardStage(
    scene: Scene,
    container: dom.HTMLElement,
    onEdit: (String, LeaderboardRowKey, LeaderboardRowEdit => LeaderboardRowEdit) => Unit,
    onReset: String => Unit,
    onSeekBeat: Int => Unit,
    onClose: () => Unit
):
  private val CanvasW = 1600
  private val CanvasH = 1040

  private val canvas = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
  canvas.width = CanvasW
  canvas.height = CanvasH
  private val ctx = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]

  private val texture = LeaderboardStage.CanvasTexture(canvas)
  texture.asInstanceOf[js.Dynamic].colorSpace = "srgb"
  private val surfaceMat = MeshBasicMaterial(literal(map = texture, side = 2 /* THREE.DoubleSide */, toneMapped = false))
  private val surfaceMesh = Mesh(PlaneGeometry(1, 1), surfaceMat)
  surfaceMesh.name = "LeaderboardSurface"

  private val frameMat = MeshStandardMaterial(literal(color = 0xcbd5e1, roughness = 0.35, metalness = 0.55))
  private val trayMat  = MeshStandardMaterial(literal(color = 0x94a3b8, roughness = 0.35, metalness = 0.6))
  private val topRail    = Mesh(BoxGeometry(1, 1, 1), frameMat)
  private val bottomRail = Mesh(BoxGeometry(1, 1, 1), frameMat)
  private val leftRail   = Mesh(BoxGeometry(1, 1, 1), frameMat)
  private val rightRail  = Mesh(BoxGeometry(1, 1, 1), frameMat)
  private val backing    = Mesh(BoxGeometry(1, 1, 1), MeshStandardMaterial(literal(color = 0x1e293b, roughness = 0.8)))
  private val markerTray = Mesh(BoxGeometry(1, 1, 1), trayMat)
  private val markerBlue = Mesh(BoxGeometry(0.14, 0.018, 0.018), MeshStandardMaterial(literal(color = 0x2563eb, roughness = 0.4)))
  private val markerRed  = Mesh(BoxGeometry(0.14, 0.018, 0.018), MeshStandardMaterial(literal(color = 0xdc2626, roughness = 0.4)))
  private val markerDark = Mesh(BoxGeometry(0.14, 0.018, 0.018), MeshStandardMaterial(literal(color = 0x0f172a, roughness = 0.4)))

  private val group = Group()
  group.name = "LeaderboardWall"
  group.add(backing, surfaceMesh, topRail, bottomRail, leftRail, rightRail, markerTray, markerBlue, markerRed, markerDark)
  scene.add(group)

  private var currentLayout: LeaderboardLayout = LeaderboardLayout.Default
  private var currentTable: LeaderboardTable   = LeaderboardTable("", Vector.empty)
  private var lastRenderKey: String            = ""
  private var canvasDraws: Int                 = 0
  private var editorVisible: Boolean           = false

  // ---- Interactive HTML Editor Overlay (shown when CameraPreset.Leaderboard is active) ----
  private val overlay = dom.document.createElement("div").asInstanceOf[html.Div]
  overlay.id = "leaderboard-editor"
  overlay.className = "leaderboard-editor"
  overlay.setAttribute("role", "region")
  overlay.setAttribute("aria-label", "Leaderboard editor")

  private val headerEl   = dom.document.createElement("div").asInstanceOf[html.Div]
  headerEl.className = "lb-header"
  private val titleWrap  = dom.document.createElement("div").asInstanceOf[html.Div]
  titleWrap.className = "lb-title-wrap"
  private val titleEl    = dom.document.createElement("span").asInstanceOf[html.Span]
  titleEl.className = "lb-title"
  titleEl.textContent = "Leaderboard"
  private val figureEl   = dom.document.createElement("span").asInstanceOf[html.Span]
  figureEl.className = "lb-figure"
  private val roleEl     = dom.document.createElement("span").asInstanceOf[html.Span]
  roleEl.className = "lb-role-badge"
  roleEl.textContent = "Leader"
  private val summaryEl  = dom.document.createElement("span").asInstanceOf[html.Span]
  summaryEl.className = "lb-summary"
  titleWrap.append(titleEl, figureEl, roleEl, summaryEl)

  private val actionsEl  = dom.document.createElement("div").asInstanceOf[html.Div]
  actionsEl.className = "lb-actions"
  private val resetBtn   = dom.document.createElement("button").asInstanceOf[html.Button]
  resetBtn.setAttribute("type", "button")
  resetBtn.className = "lb-reset"
  resetBtn.textContent = "Reset"
  resetBtn.title = "Reset Leaderboard edits for this figure"
  resetBtn.onclick = _ => onReset(currentTable.figureName)
  private val closeBtn   = dom.document.createElement("button").asInstanceOf[html.Button]
  closeBtn.setAttribute("type", "button")
  closeBtn.className = "lb-close"
  closeBtn.textContent = "\u00d7"
  closeBtn.title = "Back to Standard camera"
  closeBtn.setAttribute("aria-label", "Close Leaderboard editor")
  closeBtn.onclick = _ => onClose()
  actionsEl.append(resetBtn, closeBtn)
  headerEl.append(titleWrap, actionsEl)

  private val datalist = dom.document.createElement("datalist").asInstanceOf[dom.HTMLDataListElement]
  datalist.id = "leaderboard-categories"

  private val tableWrap = dom.document.createElement("div").asInstanceOf[html.Div]
  tableWrap.className = "lb-table-wrap"
  private val tableEl = dom.document.createElement("table").asInstanceOf[html.Table]
  tableEl.className = "lb-table"
  private val thead = dom.document.createElement("thead")
  thead.innerHTML = "<tr><th>Bar</th><th>Count</th><th>Category</th><th>Foot</th><th>Rule</th><th>Exc</th><th>Status</th><th>Note</th></tr>"
  private val tbody = dom.document.createElement("tbody")
  tableEl.append(thead, tbody)
  tableWrap.append(tableEl)

  private val hintEl = dom.document.createElement("div").asInstanceOf[html.Div]
  hintEl.className = "lb-hint"
  hintEl.textContent = "Leader steps only \u00b7 Type any new category to add it to suggestions \u00b7 Click a count to jump"

  overlay.append(headerEl, datalist, tableWrap, hintEl)
  container.appendChild(overlay)

  private var builtStructureKey: String = ""
  private var builtCategories: Vector[String] = Vector.empty
  private var rowEls: Vector[(LeaderboardRowKey, html.TableRow, html.Input, html.Select, html.Span, html.Input, html.Span, html.Input)] = Vector.empty

  place(currentLayout)

  def layout: LeaderboardLayout = currentLayout

  def place(next: LeaderboardLayout): Unit =
    currentLayout = next
    val w = next.width
    val h = next.height
    val frameT = 0.055
    val frameD = 0.04
    group.position.set(next.center.x, next.center.y, next.center.z)
    group.rotation.y = next.yaw
    surfaceMesh.position.set(0, 0, 0.005)
    surfaceMesh.scale.set(w, h, 1)
    backing.position.set(0, 0, -0.015)
    backing.scale.set(w + frameT * 2, h + frameT * 2, 0.025)
    topRail.position.set(0, h / 2 + frameT / 2, 0)
    topRail.scale.set(w + frameT * 2, frameT, frameD)
    bottomRail.position.set(0, -h / 2 - frameT / 2, 0)
    bottomRail.scale.set(w + frameT * 2, frameT, frameD)
    leftRail.position.set(-w / 2 - frameT / 2, 0, 0)
    leftRail.scale.set(frameT, h, frameD)
    rightRail.position.set(w / 2 + frameT / 2, 0, 0)
    rightRail.scale.set(frameT, h, frameD)
    markerTray.position.set(0, -h / 2 - frameT - 0.01, 0.055)
    markerTray.scale.set(w * 0.42, 0.02, 0.08)
    markerBlue.position.set(-0.22, -h / 2 - frameT + 0.009, 0.06)
    markerRed.position.set(0.0, -h / 2 - frameT + 0.009, 0.06)
    markerDark.position.set(0.22, -h / 2 - frameT + 0.009, 0.06)

  def setEditorOpen(open: Boolean): Unit =
    if editorVisible != open then
      editorVisible = open
      overlay.classList.toggle("open", open)

  def isEditorOpen: Boolean = editorVisible

  /** Raycasts a pointer click on the WebGL canvas against the 3D whiteboard surface. */
  def hitsBoard(clientX: Double, clientY: Double, cam: PerspectiveCamera, domCanvas: dom.HTMLCanvasElement): Boolean =
    if !group.visible then false
    else
      val r = domCanvas.getBoundingClientRect()
      if r.width <= 0 || r.height <= 0 then false
      else
        val ndcX = ((clientX - r.left) / r.width) * 2.0 - 1.0
        val ndcY = -((clientY - r.top) / r.height) * 2.0 + 1.0
        val rc   = LeaderboardStage.Raycaster()
        rc.setFromCamera(literal(x = ndcX, y = ndcY), cam)
        val hits = rc.intersectObject(surfaceMesh, false)
        hits.length > 0

  /** Updates both the 3D canvas texture (only when table state changed) and the HTML editor overlay. */
  def update(table: LeaderboardTable): Unit =
    currentTable = table
    val key = renderKeyOf(table)
    if key != lastRenderKey then
      lastRenderKey = key
      renderCanvas(table)
      syncEditor(table)

  private def renderKeyOf(t: LeaderboardTable): String =
    val sb = new StringBuilder()
    sb.append(t.figureName).append('|').append(t.activeBar).append(':').append(t.activeCount).append('|')
    t.rows.foreach { r =>
      sb.append(r.bar).append(',').append(r.count).append(',').append(r.category).append(',')
        .append(r.footLabel).append(',').append(r.exception).append(',').append(r.ruleStatus.ordinal)
        .append(',').append(r.note).append(';')
    }
    sb.toString()

  private def syncCategories(cats: Vector[String]): Unit =
    if cats != builtCategories then
      builtCategories = cats
      datalist.innerHTML = ""
      cats.foreach { c =>
        val opt = dom.document.createElement("option").asInstanceOf[html.Option]
        opt.value = c
        datalist.appendChild(opt)
      }

  private def syncEditor(table: LeaderboardTable): Unit =
    figureEl.textContent = table.figureName
    resetBtn.disabled = !table.hasEdits
    val flagged = table.flaggedCount
    val exc     = table.exceptionCount
    summaryEl.textContent =
      if flagged > 0 && exc > 0 then s"$flagged flagged \u00b7 $exc exc"
      else if flagged > 0 then s"$flagged flagged"
      else if exc > 0 then s"$exc exception"
      else "Rule OK"
    summaryEl.className =
      if flagged > 0 then "lb-summary flagged"
      else if exc > 0 then "lb-summary exception"
      else "lb-summary ok"
    syncCategories(table.categorySuggestions)

    val structKey = table.figureName + "#" + table.rows.map(r => s"${r.bar}:${r.count}").mkString(",")
    if structKey != builtStructureKey then
      builtStructureKey = structKey
      rebuildRows(table)
    else
      patchRows(table)

  private def rebuildRows(table: LeaderboardTable): Unit =
    tbody.innerHTML = ""
    val built = Vector.newBuilder[(LeaderboardRowKey, html.TableRow, html.Input, html.Select, html.Span, html.Input, html.Span, html.Input)]
    table.rows.foreach { row =>
      val tr = dom.document.createElement("tr").asInstanceOf[html.TableRow]
      tr.setAttribute("data-lb-bar", row.bar.toString)
      tr.setAttribute("data-count", row.count.toString)
      tr.setAttribute("data-beat", row.beat.toString)

      val tdBar = dom.document.createElement("td").asInstanceOf[html.TableCell]
      tdBar.className = "lb-col-bar"
      tdBar.textContent = row.bar.toString

      val tdCount = dom.document.createElement("td").asInstanceOf[html.TableCell]
      tdCount.className = "lb-col-count"
      val countBtn = dom.document.createElement("button").asInstanceOf[html.Button]
      countBtn.setAttribute("type", "button")
      countBtn.className = if row.count == 1 || row.count == 5 then "lb-count-btn accent" else "lb-count-btn"
      countBtn.textContent = row.count.toString
      countBtn.title = s"Jump to Bar ${row.bar}, Count ${row.count}"
      countBtn.onclick = _ => onSeekBeat(row.beat)
      tdCount.appendChild(countBtn)

      val tdCat = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val catInput = dom.document.createElement("input").asInstanceOf[html.Input]
      catInput.setAttribute("type", "text")
      catInput.setAttribute("list", "leaderboard-categories")
      catInput.setAttribute("autocomplete", "off")
      catInput.className = "lb-category"
      catInput.value = row.category
      catInput.placeholder = "Category…"
      catInput.setAttribute("aria-label", s"Category for bar ${row.bar} count ${row.count}")
      val commitCat = () =>
        emitRowEdit(row.key, cur => cur.copy(category = Some(catInput.value)))
      catInput.oninput = _ => commitCat()
      catInput.onchange = _ => commitCat()
      tdCat.appendChild(catInput)

      val tdFoot = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val footSel = dom.document.createElement("select").asInstanceOf[html.Select]
      footSel.className = "lb-foot"
      footSel.setAttribute("aria-label", s"Foot for bar ${row.bar} count ${row.count}")
      for (v, lbl) <- Seq("" -> "\u2014", "L" -> "L", "R" -> "R") do
        val o = dom.document.createElement("option").asInstanceOf[html.Option]
        o.value = v; o.textContent = lbl
        footSel.appendChild(o)
      footSel.value = row.foot match
        case None             => ""
        case Some(Foot.Left)  => "L"
        case Some(Foot.Right) => "R"
      footSel.onchange = _ =>
        val nextFoot: Option[Foot] = footSel.value match
          case "L" => Some(Foot.Left)
          case "R" => Some(Foot.Right)
          case _   => None
        emitRowEdit(row.key, cur => cur.copy(foot = Some(nextFoot)))
      tdFoot.appendChild(footSel)

      val tdExp = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val expSpan = dom.document.createElement("span").asInstanceOf[html.Span]
      expSpan.className = "lb-expected"
      expSpan.textContent = row.expectedFootLabel
      tdExp.appendChild(expSpan)

      val tdExc = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val excInput = dom.document.createElement("input").asInstanceOf[html.Input]
      excInput.setAttribute("type", "checkbox")
      excInput.className = "lb-exception"
      excInput.checked = row.exception
      excInput.title = "Mark as explicit FootstepRule exception"
      excInput.setAttribute("aria-label", s"Exception for bar ${row.bar} count ${row.count}")
      excInput.onchange = _ =>
        emitRowEdit(row.key, cur => cur.copy(exception = Some(excInput.checked)))
      tdExc.appendChild(excInput)

      val tdStatus = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val statusSpan = dom.document.createElement("span").asInstanceOf[html.Span]
      tdStatus.appendChild(statusSpan)

      val tdNote = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val noteInput = dom.document.createElement("input").asInstanceOf[html.Input]
      noteInput.setAttribute("type", "text")
      noteInput.className = "lb-note"
      noteInput.value = row.note
      noteInput.placeholder = "Note…"
      noteInput.setAttribute("aria-label", s"Note for bar ${row.bar} count ${row.count}")
      val commitNote = () =>
        emitRowEdit(row.key, cur => cur.copy(note = Some(noteInput.value)))
      noteInput.oninput = _ => commitNote()
      noteInput.onchange = _ => commitNote()
      tdNote.appendChild(noteInput)

      tr.append(tdBar, tdCount, tdCat, tdFoot, tdExp, tdExc, tdStatus, tdNote)
      tbody.appendChild(tr)
      applyRowState(table, row, tr, catInput, footSel, expSpan, excInput, statusSpan, noteInput)
      built += ((row.key, tr, catInput, footSel, expSpan, excInput, statusSpan, noteInput))
    }
    rowEls = built.result()

  private def patchRows(table: LeaderboardTable): Unit =
    val byKey = table.rows.map(r => r.key -> r).toMap
    rowEls.foreach { (key, tr, catInput, footSel, expSpan, excInput, statusSpan, noteInput) =>
      byKey.get(key).foreach { row =>
        applyRowState(table, row, tr, catInput, footSel, expSpan, excInput, statusSpan, noteInput)
      }
    }

  private def applyRowState(
      table: LeaderboardTable,
      row: LeaderboardRow,
      tr: html.TableRow,
      catInput: html.Input,
      footSel: html.Select,
      expSpan: html.Span,
      excInput: html.Input,
      statusSpan: html.Span,
      noteInput: html.Input
  ): Unit =
    val active = table.isActive(row)
    tr.classList.toggle("active", active)
    tr.classList.toggle("flagged", row.ruleStatus.isFlagged)
    tr.classList.toggle("exception", row.ruleStatus == LeaderboardRuleStatus.Exception)
    tr.classList.toggle("edited", row.edited)
    if dom.document.activeElement != catInput && catInput.value != row.category then catInput.value = row.category
    val footVal = row.foot match
      case None             => ""
      case Some(Foot.Left)  => "L"
      case Some(Foot.Right) => "R"
    if dom.document.activeElement != footSel && footSel.value != footVal then footSel.value = footVal
    expSpan.textContent = row.expectedFootLabel
    if excInput.checked != row.exception then excInput.checked = row.exception
    statusSpan.textContent = row.ruleStatus.label
    statusSpan.className = row.ruleStatus match
      case LeaderboardRuleStatus.Valid             => "lb-status ok"
      case LeaderboardRuleStatus.Exception         => "lb-status exception"
      case LeaderboardRuleStatus.FlaggedOtherFoot  => "lb-status flagged"
      case LeaderboardRuleStatus.FlaggedPauseCount => "lb-status flagged"
    if dom.document.activeElement != noteInput && noteInput.value != row.note then noteInput.value = row.note

  private def emitRowEdit(key: LeaderboardRowKey, fn: LeaderboardRowEdit => LeaderboardRowEdit): Unit =
    onEdit(currentTable.figureName, key, fn)

  def forceRebuild(): Unit =
    builtStructureKey = ""
    lastRenderKey = ""

  // ---- High-DPI 2D Canvas Renderer for the 3D Whiteboard ----
  private def renderCanvas(table: LeaderboardTable): Unit =
    val g = ctx
    g.fillStyle = "#f8fafc"
    g.fillRect(0, 0, CanvasW, CanvasH)

    g.strokeStyle = "rgba(148, 163, 184, 0.14)"
    g.lineWidth = 1
    var gx = 40
    while gx < CanvasW do
      g.beginPath(); g.moveTo(gx, 108); g.lineTo(gx, CanvasH - 36); g.stroke()
      gx += 80

    g.fillStyle = "#0f172a"
    g.fillRect(0, 0, CanvasW, 104)
    g.fillStyle = "#f5c542"
    g.fillRect(0, 100, CanvasW, 4)

    g.textBaseline = "middle"
    g.textAlign = "left"
    g.fillStyle = "#ffffff"
    g.font = "700 42px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.fillText("LEADERBOARD", 36, 52)

    val figText = if table.figureName.nonEmpty then table.figureName else "Salsa Studio"
    g.fillStyle = "#f5c542"
    g.font = "600 32px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.fillText(figText, 385, 53)

    drawPill(g, CanvasW - 430, 30, 170, 44, "#1e3a5f", "#93c5fd", "LEADER ONLY")

    val (sumBg, sumFg, sumTxt) =
      if table.flaggedCount > 0 then ("#7f1d1d", "#fecaca", s"${table.flaggedCount} FLAGGED")
      else if table.exceptionCount > 0 then ("#78350f", "#fde68a", s"${table.exceptionCount} EXCEPTION")
      else ("#14532d", "#bbf7d0", "RULE OK")
    drawPill(g, CanvasW - 242, 30, 206, 44, sumBg, sumFg, sumTxt)

    val colY = 112
    val colH = 48
    g.fillStyle = "#e2e8f0"
    g.fillRect(24, colY, CanvasW - 48, colH)

    val cols = Array(
      (44, "BAR"),
      (140, "COUNT"),
      (275, "CATEGORY"),
      (590, "FOOT"),
      (715, "RULE"),
      (855, "STATUS"),
      (1130, "NOTE")
    )
    g.fillStyle = "#334155"
    g.font = "700 22px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.textAlign = "left"
    cols.foreach { (x, lbl) => g.fillText(lbl, x, colY + colH / 2) }

    val rows = table.rows
    val bodyTop = colY + colH + 6
    val bodyH   = CanvasH - bodyTop - 44
    if rows.nonEmpty then
      val rowH = math.min(72.0, math.max(24.0, bodyH.toDouble / rows.size))
      val fontSize = if rowH >= 48 then 26 else if rowH >= 32 then 21 else 17
      val smallFont = if rowH >= 48 then 22 else if rowH >= 32 then 18 else 15
      rows.zipWithIndex.foreach { (row, idx) =>
        val y = bodyTop + idx * rowH
        val active = table.isActive(row)
        val bg =
          if active then "#fef3c7"
          else if row.ruleStatus.isFlagged then "#fee2e2"
          else if row.ruleStatus == LeaderboardRuleStatus.Exception then "#ffedd5"
          else if idx % 2 == 0 then "#ffffff"
          else "#f1f5f9"
        g.fillStyle = bg
        g.fillRect(24, y, CanvasW - 48, rowH - 2)
        if active then
          g.fillStyle = "#d97706"
          g.fillRect(24, y, 8, rowH - 2)
        else if row.ruleStatus.isFlagged then
          g.fillStyle = "#dc2626"
          g.fillRect(24, y, 6, rowH - 2)

        val cy = y + (rowH - 2) / 2
        g.textAlign = "left"
        g.fillStyle = "#475569"
        g.font = s"600 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.bar.toString, 48, cy)

        g.fillStyle = if row.count == 1 || row.count == 5 then "#0f172a" else "#334155"
        g.font = s"${if row.count == 1 || row.count == 5 then 800 else 600} ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.count.toString, 155, cy)

        g.fillStyle = if row.category.equalsIgnoreCase("Pause") then "#64748b" else "#0f172a"
        g.font = s"600 ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(truncate(row.category, 18), 275, cy)

        g.fillStyle = row.foot match
          case Some(Foot.Left)  => "#1d4ed8"
          case Some(Foot.Right) => "#0369a1"
          case None             => "#94a3b8"
        g.font = s"700 ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.footLabel, 605, cy)

        g.fillStyle = "#64748b"
        g.font = s"600 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.expectedFootLabel, 730, cy)

        val (sBg, sFg) = row.ruleStatus match
          case LeaderboardRuleStatus.Valid             => ("#dcfce7", "#166534")
          case LeaderboardRuleStatus.Exception         => ("#fef08a", "#854d0e")
          case LeaderboardRuleStatus.FlaggedOtherFoot  => ("#fecaca", "#991b1b")
          case LeaderboardRuleStatus.FlaggedPauseCount => ("#fecaca", "#991b1b")
        val pillH = math.min(34.0, rowH - 8)
        drawPill(g, 855, cy - pillH / 2, 230, pillH, sBg, sFg, row.ruleStatus.label, smallFont - 2)

        g.fillStyle = "#475569"
        g.font = s"500 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(truncate(row.note, 26), 1130, cy)
      }

    g.fillStyle = "#64748b"
    g.font = "500 18px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.textAlign = "left"
    g.fillText("Camera \u2192 Leaderboard (or click board) to edit categories, feet & exceptions", 32, CanvasH - 20)

    texture.asInstanceOf[js.Dynamic].needsUpdate = true
    canvasDraws += 1

  private def drawPill(
      g: dom.CanvasRenderingContext2D,
      x: Double, y: Double, w: Double, h: Double,
      bg: String, fg: String, text: String,
      fontSize: Int = 20
  ): Unit =
    g.fillStyle = bg
    g.fillRect(x, y, w, h)
    g.fillStyle = fg
    g.font = s"700 ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.textAlign = "center"
    g.textBaseline = "middle"
    g.fillText(text, x + w / 2, y + h / 2)
    g.textAlign = "left"

  private def truncate(s: String, maxLen: Int): String =
    if s.length <= maxLen then s else s.take(maxLen - 1) + "\u2026"

  def status: js.Dynamic =
    literal(
      visible = group.visible,
      editorOpen = editorVisible,
      figure = currentTable.figureName,
      hasEdits = currentTable.hasEdits,
      flaggedCount = currentTable.flaggedCount,
      exceptionCount = currentTable.exceptionCount,
      canvasDraws = canvasDraws,
      layout = literal(
        center = js.Array(currentLayout.center.x, currentLayout.center.y, currentLayout.center.z),
        width = currentLayout.width,
        height = currentLayout.height,
        yaw = currentLayout.yaw,
        leftEdgeX = currentLayout.leftEdge.x,
        rightEdgeX = currentLayout.rightEdge.x
      ),
      categories = js.Array(currentTable.categorySuggestions*),
      rows = js.Array(currentTable.rows.map { r =>
        literal(
          bar = r.bar,
          count = r.count,
          beat = r.beat,
          category = r.category,
          foot = r.footLabel,
          expectedFoot = r.expectedFootLabel,
          exception = r.exception,
          status = r.ruleStatus.label,
          note = r.note,
          edited = r.edited,
          active = currentTable.isActive(r)
        )
      }*),
      exceptions = js.Array(currentTable.exceptions.map { r =>
        literal(bar = r.bar, count = r.count, category = r.category, foot = r.footLabel, expectedFoot = r.expectedFootLabel, status = r.ruleStatus.label, exception = r.exception)
      }*)
    )

object LeaderboardStage:
  @js.native
  @JSImport("three", "CanvasTexture")
  class CanvasTexture(canvas: html.Canvas) extends js.Object

  @js.native
  @JSImport("three", "Raycaster")
  class Raycaster() extends js.Object:
    def setFromCamera(coords: js.Object, camera: PerspectiveCamera): Unit = js.native
    def intersectObject(obj: Object3D, recursive: Boolean): js.Array[js.Dynamic] = js.native
