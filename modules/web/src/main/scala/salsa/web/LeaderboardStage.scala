package salsa.web

import org.scalajs.dom
import org.scalajs.dom.html
import salsa.dsl.{Dancer, Foot}
import salsa.engine.{HandHoldChoice, LeaderboardBarMove, LeaderboardCategory, LeaderboardDirection, LeaderboardEditorPlacement, LeaderboardHandLevel, LeaderboardLayout, LeaderboardNav, LeaderboardTurn, LeaderboardViewport, LeaderboardRow, LeaderboardRowEdit, LeaderboardRowKey, LeaderboardRuleStatus, LeaderboardTable, YoutubeClipBoard}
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
    onBarStep: Int => Unit,
    onClose: () => Unit,
    val dancer: Dancer = Dancer.Leader,
    onMoveEdit: (String, Int, Option[String]) => Unit = (_, _, _) => (),
    onTrainMl: () => Unit = () => ()
):
  private val isLeader: Boolean = dancer == Dancer.Leader
  private val boardName: String = if isLeader then "Leaderboard" else "Followerboard"
  private val boardTitleUpper: String = if isLeader then "LEADERBOARD" else "FOLLOWERBOARD"
  private val roleLabel: String = if isLeader then "Leader" else "Follower"
  private val rolePillText: String = if isLeader then "LEADER ONLY" else "FOLLOWER ONLY"
  private val accentHex: String = if isLeader then "#f5c542" else "#fb7185"
  private val rolePillBg: String = if isLeader then "#1e3a5f" else "#4c1d3d"
  private val rolePillFg: String = if isLeader then "#93c5fd" else "#fda4af"
  private val datalistId: String = if isLeader then "leaderboard-categories" else "followerboard-categories"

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
  surfaceMesh.name = boardName + "Surface"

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
  group.name = boardName + "Wall"
  group.add(backing, surfaceMesh, topRail, bottomRail, leftRail, rightRail, markerTray, markerBlue, markerRed, markerDark)
  scene.add(group)

  private var currentLayout: LeaderboardLayout = if isLeader then LeaderboardLayout.Default else LeaderboardLayout.FollowerDefault
  private var currentTable: LeaderboardTable   = LeaderboardTable("", Vector.empty, dancer = dancer)
  private var lastRenderKey: String            = ""
  private var canvasDraws: Int                 = 0
  private var editorVisible: Boolean           = false
  private var placement: LeaderboardEditorPlacement = LeaderboardEditorPlacement.Centered
  private var viewportTopBar: Int              = 1
  private var lastActiveBar: Int               = 0
  private var lastFigureName: String           = ""

  // ---- Interactive HTML Editor Overlay (shown when CameraPreset.Leaderboard is active) ----
  private val overlay = dom.document.createElement("div").asInstanceOf[html.Div]
  overlay.id = if isLeader then "leaderboard-editor" else "followerboard-editor"
  overlay.className = "leaderboard-editor " + (if isLeader then "leader" else "follower") + " centered"
  overlay.setAttribute("role", "region")
  overlay.setAttribute("aria-label", boardName + " editor")

  private val headerEl   = dom.document.createElement("div").asInstanceOf[html.Div]
  headerEl.className = "lb-header"
  private val titleWrap  = dom.document.createElement("div").asInstanceOf[html.Div]
  titleWrap.className = "lb-title-wrap"
  private val titleEl    = dom.document.createElement("span").asInstanceOf[html.Span]
  titleEl.className = "lb-title"
  titleEl.textContent = boardName
  private val figureEl   = dom.document.createElement("span").asInstanceOf[html.Span]
  figureEl.className = "lb-figure"
  private val roleEl     = dom.document.createElement("span").asInstanceOf[html.Span]
  roleEl.className = "lb-role-badge"
  roleEl.textContent = roleLabel
  private val summaryEl  = dom.document.createElement("span").asInstanceOf[html.Span]
  summaryEl.className = "lb-summary"
  titleWrap.append(titleEl, figureEl, roleEl, summaryEl)

  private val actionsEl  = dom.document.createElement("div").asInstanceOf[html.Div]
  actionsEl.className = "lb-actions"
  private val resetBtn   = dom.document.createElement("button").asInstanceOf[html.Button]
  resetBtn.setAttribute("type", "button")
  resetBtn.className = "lb-reset"
  resetBtn.textContent = "Reset"
  resetBtn.title = "Reset " + boardName + " edits for this figure"
  resetBtn.onclick = _ => onReset(currentTable.figureName)
  private val closeBtn   = dom.document.createElement("button").asInstanceOf[html.Button]
  closeBtn.setAttribute("type", "button")
  closeBtn.className = "lb-close"
  closeBtn.textContent = "\u00d7"
  closeBtn.title = "Close " + boardName + " editor"
  closeBtn.setAttribute("aria-label", "Close " + boardName + " editor")
  closeBtn.onclick = _ => onClose()
  private val barNav = dom.document.createElement("div").asInstanceOf[html.Div]
  barNav.className = "lb-bar-nav"
  barNav.setAttribute("role", "group")
  barNav.setAttribute("aria-label", "Phrase navigation")
  private val prevBarBtn = dom.document.createElement("button").asInstanceOf[html.Button]
  prevBarBtn.setAttribute("type", "button")
  prevBarBtn.className = "lb-prev-bar"
  prevBarBtn.textContent = "‹ Phrase"
  prevBarBtn.title = "Previous phrase"
  prevBarBtn.setAttribute("aria-label", "Previous phrase")
  prevBarBtn.onclick = _ => onBarStep(-1)
  private val barLabelEl = dom.document.createElement("span").asInstanceOf[html.Span]
  barLabelEl.className = "lb-bar-label"
  barLabelEl.setAttribute("aria-live", "polite")
  private val nextBarBtn = dom.document.createElement("button").asInstanceOf[html.Button]
  nextBarBtn.setAttribute("type", "button")
  nextBarBtn.className = "lb-next-bar"
  nextBarBtn.textContent = "Phrase ›"
  nextBarBtn.title = "Next phrase"
  nextBarBtn.setAttribute("aria-label", "Next phrase")
  nextBarBtn.onclick = _ => onBarStep(+1)
  barNav.append(prevBarBtn, barLabelEl, nextBarBtn)
  private val trainMlBtn = dom.document.createElement("button").asInstanceOf[html.Button]
  trainMlBtn.setAttribute("type", "button")
  trainMlBtn.className = "lb-train-ml"
  trainMlBtn.textContent = "Train ML"
  trainMlBtn.title = "Retrain 8-count ML step classifier with board corrections"
  trainMlBtn.onclick = _ => onTrainMl()
  actionsEl.append(barNav, trainMlBtn, resetBtn, closeBtn)

  def setMlStatus(label: String, tooltip: String, busy: Boolean = false): Unit =
    trainMlBtn.textContent = label
    trainMlBtn.title = tooltip
    trainMlBtn.disabled = busy
  headerEl.append(titleWrap, actionsEl)

  private val datalist = dom.document.createElement("datalist").asInstanceOf[dom.HTMLDataListElement]
  datalist.id = datalistId

  private val tableWrap = dom.document.createElement("div").asInstanceOf[html.Div]
  tableWrap.className = "lb-table-wrap"
  private val tableEl = dom.document.createElement("table").asInstanceOf[html.Table]
  tableEl.className = "lb-table"
  private val thead = dom.document.createElement("thead")
  thead.innerHTML = "<tr><th>Phrase</th><th>Count</th><th>Category</th><th title=\"Foot (color shows rule status: green = OK, amber = Exception, red = Flagged)\">Foot</th><th>Direction</th><th title=\"Foot turn in degrees (Step: in the air, Turn: pivot on the floor)\">Turn</th><th title=\"Pivot of the weighted supporting foot on the floor in degrees (+ CCW, - CW)\">Pivot</th><th>Exc</th><th title=\"Handhold (shown only when it changes)\">Handhold</th><th title=\"Hand height plane (Hip to Top Shelf), shown only when it changes\">Level</th><th>Note</th></tr>"
  private val tbody = dom.document.createElement("tbody")
  tableEl.append(thead, tbody)
  tableWrap.append(tableEl)

  private val hintEl = dom.document.createElement("div").asInstanceOf[html.Div]
  hintEl.className = "lb-hint"
  hintEl.textContent = "Leader steps only \u00b7 Type any new category to add it to suggestions \u00b7 Click a count to jump"

  overlay.append(headerEl, datalist, movesList, tableWrap, hintEl)
  container.appendChild(overlay)

  private var builtStructureKey: String = ""
  private var moveInputs: Map[Int, html.Input] = Map.empty
  private val movesListId: String = datalistId + "-moves"
  private val movesList = dom.document.createElement("datalist").asInstanceOf[dom.HTMLDataListElement]
  movesList.id = movesListId
  LeaderboardBarMove.Suggestions.foreach { m => val o = dom.document.createElement("option").asInstanceOf[html.Option]; o.value = m; movesList.appendChild(o) }
  private var turnInputs: Map[LeaderboardRowKey, html.Input] = Map.empty
  private var pivotInputs: Map[LeaderboardRowKey, html.Input] = Map.empty
  private var dirSelects: Map[LeaderboardRowKey, html.Select] = Map.empty
  private var handHoldSelects: Map[LeaderboardRowKey, html.Select] = Map.empty
  private var handLevelSelects: Map[LeaderboardRowKey, html.Select] = Map.empty
  private var builtCategories: Vector[String] = Vector.empty
  private var rowEls: Vector[(LeaderboardRowKey, html.TableRow, html.Input, html.Select, html.Input, html.Input)] = Vector.empty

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

  def setPlacement(next: LeaderboardEditorPlacement): Unit =
    if placement != next then
      placement = next
      overlay.classList.toggle("centered", next == LeaderboardEditorPlacement.Centered)
      overlay.classList.toggle("side-right", next == LeaderboardEditorPlacement.SideRight)

  def currentPlacement: LeaderboardEditorPlacement = placement

  /** Shifts the 2-bar whiteboard viewport by delta bars (-1 or +1) like a scrollbar step and scrolls the editor. */
  def stepViewport(delta: Int): Unit =
    val bars = currentTable.barCount
    val next = LeaderboardViewport.step(viewportTopBar, delta, bars)
    if next != viewportTopBar then
      viewportTopBar = next
      lastRenderKey = ""
      renderCanvas(currentTable)
      syncBarNav(currentTable)
      scrollEditorToBar(viewportTopBar)

  private def scrollEditorToBar(bar: Int): Unit =
    rowEls.find(_._1.bar == bar).foreach { case (_, tr, _, _, _, _) =>
      tr.asInstanceOf[js.Dynamic].scrollIntoView(literal(block = "start", behavior = "smooth"))
    }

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
    if table.figureName != lastFigureName then
      lastFigureName = table.figureName
      viewportTopBar = 1
      lastActiveBar = 0
    if table.activeCount > 0 && table.activeBar != lastActiveBar then
      lastActiveBar = table.activeBar
      viewportTopBar = LeaderboardViewport.followActive(viewportTopBar, table.activeBar, table.barCount)
      if editorVisible && !overlay.contains(dom.document.activeElement) then
        rowEls.find(e => e._1.bar == table.activeBar && e._1.count == table.activeCount).foreach { case (_, tr, _, _, _, _) =>
          tr.asInstanceOf[js.Dynamic].scrollIntoView(literal(block = "nearest"))
        }
    else
      viewportTopBar = LeaderboardViewport.clampTopBar(viewportTopBar, table.barCount)
    val key = renderKeyOf(table)
    if key != lastRenderKey then
      lastRenderKey = key
      renderCanvas(table)
      syncEditor(table)

  private def renderKeyOf(t: LeaderboardTable): String =
    val sb = new StringBuilder()
    sb.append(t.figureName).append('|').append(t.activeBar).append(':').append(t.activeCount).append('@').append(viewportTopBar).append('|').append(t.barMoves.toVector.sortBy(_._1).mkString(",")).append('|').append(t.barStartHandHolds.toVector.sortBy(_._1).mkString(",")).append('|').append(t.barStartPositions.toVector.sortBy(_._1).mkString(",")).append('|').append(t.barTurns.toVector.sortBy(_._1).mkString(",")).append('|')
    t.rows.foreach { r =>
      sb.append(r.bar).append(',').append(r.count).append(',').append(r.category).append(',')
        .append(r.footLabel).append(',').append(r.directionShortLabel).append(',').append(r.exception).append(',').append(r.ruleStatus.ordinal)
        .append(',').append(r.handHoldDisplayLabel).append(',').append(r.handLevelDisplayShortLabel)
        .append(',').append(r.note).append(',').append(r.turnLabel).append(';')
    }
    sb.toString()

  private def syncCategories(cats: Vector[String]): Unit =
    if cats != builtCategories then
      builtCategories = cats
      datalist.innerHTML = ""
      cats.foreach { c =>
        val opt = dom.document.createElement("option").asInstanceOf[html.Option]
        opt.value = c
        opt.label = LeaderboardCategory.describe(c)
        datalist.appendChild(opt)
      }

  private def syncEditor(table: LeaderboardTable): Unit =
    figureEl.textContent = YoutubeClipBoard.displayName(table.figureName)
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
    syncBarNav(table)
    moveInputs.foreach { (b, in) => if dom.document.activeElement != in && in.value != table.moveOf(b) then in.value = table.moveOf(b) }

    val structKey = table.figureName + "#" + table.rows.map(r => s"${r.bar}:${r.count}").mkString(",")
    if structKey != builtStructureKey then
      builtStructureKey = structKey
      rebuildRows(table)
    else
      patchRows(table)

  private def syncBarNav(table: LeaderboardTable): Unit =
    val win = LeaderboardViewport.window(table.barCount, viewportTopBar)
    barLabelEl.textContent = win.label
    prevBarBtn.disabled = !LeaderboardViewport.canStep(viewportTopBar, -1, table.barCount)
    nextBarBtn.disabled = !LeaderboardViewport.canStep(viewportTopBar, +1, table.barCount)

  private def rebuildRows(table: LeaderboardTable): Unit =
    tbody.innerHTML = ""
    val turns      = Map.newBuilder[LeaderboardRowKey, html.Input]
    val pivots     = Map.newBuilder[LeaderboardRowKey, html.Input]
    val dirs       = Map.newBuilder[LeaderboardRowKey, html.Select]
    val handHolds  = Map.newBuilder[LeaderboardRowKey, html.Select]
    val handLevels = Map.newBuilder[LeaderboardRowKey, html.Select]
    val built      = Vector.newBuilder[(LeaderboardRowKey, html.TableRow, html.Input, html.Select, html.Input, html.Input)]
    val moves = Map.newBuilder[Int, html.Input]
    var seenBars = Set.empty[Int]
    table.rows.foreach { row =>
      if !seenBars.contains(row.bar) then
        seenBars += row.bar
        val dtr = dom.document.createElement("tr").asInstanceOf[html.TableRow]
        dtr.className = "lb-bar-divider"
        dtr.setAttribute("data-lb-divider", row.bar.toString)
        val td = dom.document.createElement("td").asInstanceOf[html.TableCell]
        td.setAttribute("colspan", "11")
        val lbl = dom.document.createElement("span").asInstanceOf[html.Span]
        lbl.className = "lb-bar-divider-label"
        lbl.textContent = "Phrase " + row.bar
        val mv = dom.document.createElement("input").asInstanceOf[html.Input]
        mv.setAttribute("type", "text")
        mv.setAttribute("list", movesListId)
        mv.setAttribute("autocomplete", "off")
        mv.className = "lb-move"
        mv.placeholder = "Move…"
        mv.value = table.moveOf(row.bar)
        val sh = dom.document.createElement("span").asInstanceOf[html.Span]
        sh.className = "lb-bar-start-handhold"
        sh.textContent = if table.barStartStateLabel(row.bar).nonEmpty then "\u00b7 " + table.barStartStateLabel(row.bar) else ""
        sh.title = "Position and handhold at the start of phrase " + row.bar
        val tn = dom.document.createElement("span").asInstanceOf[html.Span]
        tn.className = "lb-bar-turns"
        val turnsTxt = table.barTurnsLabel(row.bar)
        tn.textContent = if turnsTxt.nonEmpty then "\u00b7 " + turnsTxt else ""
        tn.title = "Detected turns in phrase " + row.bar
        mv.setAttribute("aria-label", "Move for phrase " + row.bar)
        val bar = row.bar
        val commitMove = () => onMoveEdit(currentTable.figureName, bar, Some(mv.value))
        mv.oninput = _ => commitMove()
        mv.onchange = _ => commitMove()
        td.append(lbl, mv, sh, tn)
        dtr.appendChild(td)
        tbody.appendChild(dtr)
        moves += (row.bar -> mv)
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
      countBtn.title = s"Jump to Phrase ${row.bar}, Count ${row.count}"
      countBtn.onclick = _ => { onSeekBeat(row.beat); countBtn.blur() }
      tdCount.appendChild(countBtn)

      val tdCat = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val catInput = dom.document.createElement("input").asInstanceOf[html.Input]
      catInput.setAttribute("type", "text")
      catInput.setAttribute("list", datalistId)
      catInput.setAttribute("autocomplete", "off")
      catInput.className = "lb-category"
      catInput.value = row.category
      catInput.placeholder = "Category…"
      catInput.setAttribute("aria-label", s"Category for phrase ${row.bar} count ${row.count}")
      catInput.title = "Step: foot turns in the air · Turn: foot turns on the floor (pivot) · type any new category"
      val commitCat = () =>
        emitRowEdit(row.key, cur => cur.copy(category = Some(catInput.value)))
      catInput.oninput = _ => commitCat()
      catInput.onchange = _ => commitCat()
      tdCat.appendChild(catInput)

      val tdFoot = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val footSel = dom.document.createElement("select").asInstanceOf[html.Select]
      footSel.className = "lb-foot"
      footSel.setAttribute("aria-label", s"Foot for phrase ${row.bar} count ${row.count}")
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

      val tdDir = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val dirSel = dom.document.createElement("select").asInstanceOf[html.Select]
      dirSel.className = "lb-direction"
      dirSel.setAttribute("aria-label", s"Direction for phrase ${row.bar} count ${row.count}")
      val emptyDirOpt = dom.document.createElement("option").asInstanceOf[html.Option]
      emptyDirOpt.value = ""; emptyDirOpt.textContent = "\u2014"
      dirSel.appendChild(emptyDirOpt)
      LeaderboardDirection.Choices.foreach { d =>
        val o = dom.document.createElement("option").asInstanceOf[html.Option]
        o.value = d.code; o.textContent = d.label
        dirSel.appendChild(o)
      }
      dirSel.value = row.direction.fold("")(_.code)
      dirSel.onchange = _ =>
        val nextDir: Option[LeaderboardDirection] = LeaderboardDirection.parse(dirSel.value)
        emitRowEdit(row.key, cur => cur.copy(direction = Some(nextDir)))
      tdDir.appendChild(dirSel)
      dirs += (row.key -> dirSel)

      val tdTurn = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val turnInput = dom.document.createElement("input").asInstanceOf[html.Input]
      turnInput.setAttribute("type", "text")
      turnInput.setAttribute("inputmode", "decimal")
      turnInput.className = "lb-turn"
      turnInput.placeholder = "0°"
      turnInput.value = LeaderboardTurn.text(row.turn)
      turnInput.title = "Foot turn in degrees, e.g. 90, -90, 180 (Step: turns in the air, Turn: pivots on the floor)"
      turnInput.setAttribute("aria-label", s"Turn for phrase ${row.bar} count ${row.count}")
      val commitTurn = () =>
        LeaderboardTurn.parse(turnInput.value) match
          case Some(t) =>
            turnInput.classList.remove("invalid")
            emitRowEdit(row.key, cur => cur.copy(turn = Some(t)))
          case None => turnInput.classList.add("invalid")
      turnInput.oninput = _ => commitTurn()
      turnInput.onchange = _ => commitTurn()
      tdTurn.appendChild(turnInput)
      turns += (row.key -> turnInput)

      val tdPivot = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val pivotInput = dom.document.createElement("input").asInstanceOf[html.Input]
      pivotInput.setAttribute("type", "text")
      pivotInput.setAttribute("inputmode", "decimal")
      pivotInput.className = "lb-pivot"
      pivotInput.placeholder = "0°"
      pivotInput.value = LeaderboardTurn.text(row.pivot)
      pivotInput.title = "Supporting-foot floor pivot in degrees (+ CCW, - CW)"
      pivotInput.setAttribute("aria-label", s"Pivot for phrase ${row.bar} count ${row.count}")
      val commitPivot = () =>
        LeaderboardTurn.parse(pivotInput.value) match
          case Some(p) =>
            pivotInput.classList.remove("invalid")
            emitRowEdit(row.key, cur => cur.copy(pivot = Some(p)))
          case None => pivotInput.classList.add("invalid")
      pivotInput.oninput = _ => commitPivot()
      pivotInput.onchange = _ => commitPivot()
      tdPivot.appendChild(pivotInput)
      pivots += (row.key -> pivotInput)

      val tdExc = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val excInput = dom.document.createElement("input").asInstanceOf[html.Input]
      excInput.setAttribute("type", "checkbox")
      excInput.className = "lb-exception"
      excInput.checked = row.exception
      excInput.title = "Mark as explicit FootstepRule exception"
      excInput.setAttribute("aria-label", s"Exception for phrase ${row.bar} count ${row.count}")
      excInput.onchange = _ =>
        emitRowEdit(row.key, cur => cur.copy(exception = Some(excInput.checked)))
      tdExc.appendChild(excInput)

      val tdHandHold = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val hhSel = dom.document.createElement("select").asInstanceOf[html.Select]
      hhSel.className = "lb-handhold"
      hhSel.setAttribute("aria-label", s"Handhold for phrase ${row.bar} count ${row.count}")
      val emptyHhOpt = dom.document.createElement("option").asInstanceOf[html.Option]
      emptyHhOpt.value = ""; emptyHhOpt.textContent = ""
      hhSel.appendChild(emptyHhOpt)
      HandHoldChoice.Options.foreach { (hh, lbl) =>
        val o = dom.document.createElement("option").asInstanceOf[html.Option]
        o.value = HandHoldChoice.value(hh); o.textContent = lbl
        hhSel.appendChild(o)
      }
      hhSel.value = if row.handHoldChanged then row.handHold.fold("")(HandHoldChoice.value) else ""
      hhSel.title = if row.handHoldChanged then row.handHoldLabel else if row.handHoldLabel.nonEmpty then s"Unchanged (${row.handHoldLabel})" else "Handhold (shown only on change)"
      hhSel.onchange = _ =>
        val nextHh = HandHoldChoice.parse(hhSel.value)
        emitRowEdit(row.key, cur => cur.copy(handHold = Some(nextHh)))
      tdHandHold.appendChild(hhSel)
      handHolds += (row.key -> hhSel)

      val tdLevel = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val lvlSel = dom.document.createElement("select").asInstanceOf[html.Select]
      lvlSel.className = "lb-level"
      lvlSel.setAttribute("aria-label", s"Hand level for phrase ${row.bar} count ${row.count}")
      val emptyLvlOpt = dom.document.createElement("option").asInstanceOf[html.Option]
      emptyLvlOpt.value = ""; emptyLvlOpt.textContent = "\u2014"
      lvlSel.appendChild(emptyLvlOpt)
      LeaderboardHandLevel.Choices.foreach { hp =>
        val o = dom.document.createElement("option").asInstanceOf[html.Option]
        o.value = LeaderboardHandLevel.value(hp); o.textContent = LeaderboardHandLevel.label(hp)
        lvlSel.appendChild(o)
      }
      lvlSel.value = if row.handLevelChanged then row.handLevel.fold("")(LeaderboardHandLevel.value) else ""
      lvlSel.title = if row.handLevelChanged then row.handLevelLabel else if row.handLevelLabel.nonEmpty then s"Unchanged (${row.handLevelLabel})" else "Hand level (shown only on change)"
      lvlSel.onchange = _ =>
        val nextLvl = LeaderboardHandLevel.parse(lvlSel.value)
        emitRowEdit(row.key, cur => cur.copy(handLevel = Some(nextLvl)))
      tdLevel.appendChild(lvlSel)
      handLevels += (row.key -> lvlSel)

      val tdNote = dom.document.createElement("td").asInstanceOf[html.TableCell]
      val noteInput = dom.document.createElement("input").asInstanceOf[html.Input]
      noteInput.setAttribute("type", "text")
      noteInput.className = "lb-note"
      noteInput.value = row.note
      noteInput.placeholder = "Note…"
      noteInput.setAttribute("aria-label", s"Note for phrase ${row.bar} count ${row.count}")
      val commitNote = () =>
        emitRowEdit(row.key, cur => cur.copy(note = Some(noteInput.value)))
      noteInput.oninput = _ => commitNote()
      noteInput.onchange = _ => commitNote()
      tdNote.appendChild(noteInput)

      tr.append(tdBar, tdCount, tdCat, tdFoot, tdDir, tdTurn, tdPivot, tdExc, tdHandHold, tdLevel, tdNote)
      tbody.appendChild(tr)
      applyRowState(table, row, tr, catInput, footSel, excInput, noteInput)
      built += ((row.key, tr, catInput, footSel, excInput, noteInput))
    }
    rowEls = built.result()
    moveInputs = moves.result()
    turnInputs = turns.result()
    pivotInputs = pivots.result()
    dirSelects = dirs.result()
    handHoldSelects = handHolds.result()
    handLevelSelects = handLevels.result()

  private def patchRows(table: LeaderboardTable): Unit =
    val byKey = table.rows.map(r => r.key -> r).toMap
    rowEls.foreach { (key, tr, catInput, footSel, excInput, noteInput) =>
      byKey.get(key).foreach { row =>
        applyRowState(table, row, tr, catInput, footSel, excInput, noteInput)
        dirSelects.get(key).foreach { ds =>
          val dv = row.direction.fold("")(_.code)
          if dom.document.activeElement != ds && ds.value != dv then ds.value = dv
        }
        turnInputs.get(key).foreach { ti =>
          if dom.document.activeElement != ti && LeaderboardTurn.parse(ti.value) != Some(row.turn) then ti.value = LeaderboardTurn.text(row.turn)
        }
        pivotInputs.get(key).foreach { pi =>
          if dom.document.activeElement != pi && LeaderboardTurn.parse(pi.value) != Some(row.pivot) then pi.value = LeaderboardTurn.text(row.pivot)
        }
        handHoldSelects.get(key).foreach { hs =>
          val hv = if row.handHoldChanged then row.handHold.fold("")(HandHoldChoice.value) else ""
          if dom.document.activeElement != hs && hs.value != hv then hs.value = hv
          hs.title = if row.handHoldChanged then row.handHoldLabel else if row.handHoldLabel.nonEmpty then s"Unchanged (${row.handHoldLabel})" else "Handhold (shown only on change)"
        }
        handLevelSelects.get(key).foreach { ls =>
          val lv = if row.handLevelChanged then row.handLevel.fold("")(LeaderboardHandLevel.value) else ""
          if dom.document.activeElement != ls && ls.value != lv then ls.value = lv
          ls.title = if row.handLevelChanged then row.handLevelLabel else if row.handLevelLabel.nonEmpty then s"Unchanged (${row.handLevelLabel})" else "Hand level (shown only on change)"
        }
      }
    }

  private def applyRowState(
      table: LeaderboardTable,
      row: LeaderboardRow,
      tr: html.TableRow,
      catInput: html.Input,
      footSel: html.Select,
      excInput: html.Input,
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
    val statusCls = row.ruleStatus match
      case LeaderboardRuleStatus.Valid             => "status-ok"
      case LeaderboardRuleStatus.Exception         => "status-exception"
      case LeaderboardRuleStatus.FlaggedOtherFoot  => "status-flagged"
      case LeaderboardRuleStatus.FlaggedPauseCount => "status-flagged"
    footSel.className = "lb-foot " + statusCls
    footSel.title = s"${row.ruleStatus.label} (expected: ${row.expectedFootLabel})"
    if excInput.checked != row.exception then excInput.checked = row.exception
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
    g.fillStyle = accentHex
    g.fillRect(0, 100, CanvasW, 4)

    g.textBaseline = "middle"
    g.textAlign = "left"
    g.fillStyle = "#ffffff"
    g.font = "700 42px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.fillText(boardTitleUpper, 36, 52)

    val figText = if table.figureName.nonEmpty then YoutubeClipBoard.displayName(table.figureName) else "Salsa Studio"
    g.fillStyle = accentHex
    g.font = "600 32px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.fillText(figText, if isLeader then 385 else 435, 53)

    val win = LeaderboardViewport.window(table.barCount, viewportTopBar)
    val roleW = if isLeader then 172 else 196
    val roleX = CanvasW - 258 - roleW
    if win.totalBars > 1 then
      drawPill(g, roleX - 204, 30, 190, 44, "#334155", "#f8fafc", win.label.toUpperCase, 18)
    drawPill(g, roleX, 30, roleW, 44, rolePillBg, rolePillFg, rolePillText, 18)

    val (sumBg, sumFg, sumTxt) =
      if table.flaggedCount > 0 then ("#7f1d1d", "#fecaca", s"${table.flaggedCount} FLAGGED")
      else if table.exceptionCount > 0 then ("#78350f", "#fde68a", s"${table.exceptionCount} EXCEPTION")
      else ("#14532d", "#bbf7d0", "RULE OK")
    drawPill(g, CanvasW - 242, 30, 206, 44, sumBg, sumFg, sumTxt, 18)

    val colY = 112
    val colH = 50
    val contentRight = if win.scrollable then CanvasW - 48 else CanvasW - 24
    val contentW     = contentRight - 24
    g.fillStyle = "#e2e8f0"
    g.fillRect(24, colY, contentW, colH)

    // Exact order: Bar, Count, Category, Foot (status-colored), Direction, Turn, Pivot, Handhold (on change), Level, Note
    val cols = Array(
      (34, "PHRASE"),
      (96, "CNT"),
      (164, "CATEGORY"),
      (352, "FOOT"),
      (446, "DIR"),
      (544, "TURN"),
      (644, "PIVOT"),
      (746, "HANDHOLD"),
      (1038, "LEVEL"),
      (1224, "NOTE")
    )
    g.fillStyle = "#334155"
    g.font = "700 22px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
    g.textAlign = "left"
    cols.foreach { (x, lbl) => g.fillText(lbl, x, colY + colH / 2) }

    // 2-bar scrollable viewport (max 16 rows) so font stays large and readable
    val visibleRows = table.rows.filter(r => r.bar >= win.startBar && r.bar <= win.endBar)
    val bodyTop = colY + colH + 8
    val bodyH   = CanvasH - bodyTop - 44
    if visibleRows.nonEmpty then
      val visBars   = visibleRows.map(_.bar).distinct
      val divH      = 44.0
      val rowH      = math.min(82.0, math.max(40.0, (bodyH.toDouble - visBars.size * divH) / visibleRows.size))
      val fontSize  = if rowH >= 64 then 30 else 25
      val smallFont = if rowH >= 64 then 25 else 22
      visibleRows.zipWithIndex.foreach { (row, idx) =>
        val barIdx = visBars.indexOf(row.bar)
        val y = bodyTop + idx * rowH + (barIdx + 1) * divH
        if idx == 0 || row.bar != visibleRows(idx - 1).bar then
          val dy = y - divH
          g.fillStyle = "#1e293b"
          g.fillRect(24, dy + 3, contentW, divH - 6)
          g.fillStyle = accentHex
          g.fillRect(24, dy + 3, 8, divH - 6)
          g.textAlign = "left"
          g.fillStyle = "#ffffff"
          g.font = "800 24px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
          g.fillText("PHRASE " + row.bar, 44, dy + divH / 2)
          g.fillStyle = accentHex
          g.font = "700 24px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
          val moveTxt = truncate(table.moveOf(row.bar), 40)
          g.fillText(moveTxt, 192, dy + divH / 2)
          val startHold = table.barStartStateLabel(row.bar)
          var nextX = 192.0 + g.measureText(moveTxt).width + 18.0
          if startHold.nonEmpty then
            g.fillStyle = "#e9d5ff"
            g.font = "600 22px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
            val shTxt = "\u00b7 " + startHold
            g.fillText(shTxt, nextX, dy + divH / 2)
            nextX += g.measureText(shTxt).width + 16.0
          val turnsLbl = table.barTurnsLabel(row.bar)
          if turnsLbl.nonEmpty then
            g.fillStyle = "#7dd3fc"
            g.font = "600 20px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
            g.fillText(truncate("\u00b7 " + turnsLbl, 54), nextX, dy + divH / 2)
        val active = table.isActive(row)
        val bg =
          if active then "#fef3c7"
          else if row.ruleStatus.isFlagged then "#fee2e2"
          else if row.ruleStatus == LeaderboardRuleStatus.Exception then "#ffedd5"
          else if idx % 2 == 0 then "#ffffff"
          else "#f1f5f9"
        g.fillStyle = bg
        g.fillRect(24, y, contentW, rowH - 3)
        // Subtle separator line between Bar 1 and Bar 2
        if idx > 0 && row.bar != visibleRows(idx - 1).bar then
          g.fillStyle = "#94a3b8"
          g.fillRect(24, y - 2, contentW, 2)
        if active then
          g.fillStyle = "#d97706"
          g.fillRect(24, y, 8, rowH - 3)
        else if row.ruleStatus.isFlagged then
          g.fillStyle = "#dc2626"
          g.fillRect(24, y, 6, rowH - 3)

        val cy = y + (rowH - 3) / 2
        g.textAlign = "left"
        g.fillStyle = "#475569"
        g.font = s"700 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.bar.toString, 42, cy)

        g.fillStyle = if row.count == 1 || row.count == 5 then "#0f172a" else "#334155"
        g.font = s"${if row.count == 1 || row.count == 5 then 800 else 600} ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.count.toString, 104, cy)

        g.fillStyle = if row.category.equalsIgnoreCase("Pause") then "#64748b" else "#0f172a"
        g.font = s"600 ${fontSize}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(truncate(row.category, 11), 164, cy)

        val pillH = math.min(36.0, rowH - 10)
        val (fBg, fFg) = row.ruleStatus match
          case LeaderboardRuleStatus.Valid =>
            if row.foot.isDefined then ("#dcfce7", "#166534") else ("#e2e8f0", "#64748b")
          case LeaderboardRuleStatus.Exception         => ("#fef08a", "#854d0e")
          case LeaderboardRuleStatus.FlaggedOtherFoot  => ("#fecaca", "#991b1b")
          case LeaderboardRuleStatus.FlaggedPauseCount => ("#fecaca", "#991b1b")
        drawPill(g, 352, cy - pillH / 2, 72, pillH, fBg, fFg, row.footLabel, smallFont)

        g.fillStyle = if row.direction.isDefined then "#0f766e" else "#94a3b8"
        g.font = s"600 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.directionShortLabel, 446, cy)

        g.fillStyle = if row.turn.exists(_ != 0.0) then "#7c3aed" else "#94a3b8"
        g.font = s"700 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.turnLabel, 544, cy)

        g.fillStyle = if row.pivot.exists(_ != 0.0) then "#0284c7" else "#94a3b8"
        g.font = s"700 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(row.pivotLabel, 644, cy)

        if row.handHoldDisplayLabel.nonEmpty then
          g.fillStyle = "#9333ea"
          g.font = s"700 ${smallFont - 2}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
          g.fillText(truncate(row.handHoldDisplayLabel, 22), 746, cy)

        g.font = s"600 ${smallFont - 2}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        if row.handLevelDisplayShortLabel.nonEmpty then
          g.fillStyle = "#0f766e"
          g.font = s"600 ${smallFont - 2}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
          g.fillText(row.handLevelDisplayShortLabel, 1038, cy)

        g.fillStyle = "#475569"
        g.font = s"500 ${smallFont}px -apple-system, BlinkMacSystemFont, Segoe UI, sans-serif"
        g.fillText(truncate(row.note, 16), 1224, cy)
      }

    // Visible scrollbar track & thumb when figure has more than 2 bars
    if win.scrollable then
      val sbX = CanvasW - 32
      val sbW = 14
      val sbY = bodyTop
      val sbH = bodyH
      g.fillStyle = "#cbd5e1"
      g.fillRect(sbX, sbY, sbW, sbH)
      val thumbY = sbY + win.thumbTop * sbH
      val thumbH = math.max(36.0, win.thumbHeight * sbH)
      g.fillStyle = "#334155"
      g.fillRect(sbX, thumbY, sbW, thumbH)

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
      placement = placement.cssClass,
      viewport = {
        val w = LeaderboardViewport.window(currentTable.barCount, viewportTopBar)
        literal(topBar = w.topBar, startBar = w.startBar, endBar = w.endBar, totalBars = w.totalBars, scrollable = w.scrollable, label = w.label)
      },
      dancer = roleLabel,
      figure = currentTable.figureName,
      hasEdits = currentTable.hasEdits,
      flaggedCount = currentTable.flaggedCount,
      exceptionCount = currentTable.exceptionCount,
      canvasDraws = canvasDraws,
      activeBar = currentTable.activeBar,
      activeCount = currentTable.activeCount,
      barCount = currentTable.barCount,
      barMoves = js.Dictionary(currentTable.bars.map(b => b.toString -> currentTable.moveOf(b))*),
      barStartHandHolds = js.Dictionary(currentTable.bars.map(b => b.toString -> currentTable.barStartHandHoldLabel(b))*),
      barTurns = js.Dictionary(currentTable.bars.map(b => b.toString -> currentTable.barTurnsLabel(b))*),
      barHeaders = js.Dictionary(currentTable.bars.map(b => b.toString -> currentTable.barHeaderLabel(b))*),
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
          direction = r.directionLabel,
          directionShort = r.directionShortLabel,
          turn = r.turn.fold[js.Any](null)(d => d),
          turnLabel = r.turnLabel,
          pivot = r.pivot.fold[js.Any](null)(d => d),
          pivotLabel = r.pivotLabel,
          handHold = r.handHoldLabel,
          handHoldChanged = r.handHoldChanged,
          handHoldDisplay = r.handHoldDisplayLabel,
          handLevel = r.handLevelLabel,
          handLevelChanged = r.handLevelChanged,
          handLevelDisplay = r.handLevelDisplayLabel,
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
