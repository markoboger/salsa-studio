package salsa.engine

import salsa.dsl.{CaptureBinding, CaptureControls, CaptureSource, CapturedFigure, CountRange, Figure, HandHold, MotionClip, Position}

/** One figure cut from a YouTube training video of a training author (Yant y Polina (Poly Na), jose lunares 2).
  * The downloaded clip files are only used for analysis; Salsa Studio plays the YouTube video itself in the
  * background, from startSec to endSec, and loops back to startSec (YoutubeClipLoop).
  */
final case class YoutubeTrainingClip(
    id: String,
    videoId: String,
    author: String,
    index: Int,
    slug: String,
    onScreenLabel: String,
    startSec: Double,
    endSec: Double,
    category: Option[String] = None
):
  def durationSec: Double = endSec - startSec

  /** Direct YouTube link to the clip's start (fallback / reference), e.g. https://youtu.be/K9jNJCZ420E?t=18 */
  def youtubeUrl: String = s"https://youtu.be/$videoId?t=${math.floor(startSec).toInt}"

  /** Label in the Figure menu: the on-screen figure name, prefixed by its category where the video shows one. */
  def menuLabel: String = category.fold(onScreenLabel)(c => s"$c · $onScreenLabel")

  /** Filename stem on ORICO / web/public/mocap/training, e.g. "01_BasicStep_closed". */
  def clipStem: String = f"$index%02d_$slug"

  /** Expected web asset path for the GVHMR clothed SMPL-X GLB of this clip. */
  def gvhmrClothedAsset: String = s"mocap/training/$videoId/${clipStem}_gvhmr_smplx_clothed.glb"


/** The YouTube training clip catalog (generated from the clip manifests on ORICO:
  * /Volumes/ORICO/rgb-mocap-prototype/clips/<videoId>/manifest.json; mirrored as web/public/mocap/youtube_training_clips.json).
  */
object YoutubeTrainingClips:
  val YantYPolina: String  = "Yant y Polina (Poly Na)"
  val JoseLunares: String  = "jose lunares 2"
  val LibraryOfDance: String = "Library of Dance"

  /** Prefix of the Figure menu option values of YouTube clips (Library of Dance takes keep their plain labels). */
  val MenuPrefix: String = "yt:"

  val All: Vector[YoutubeTrainingClip] = Vector(
    YoutubeTrainingClip("yt:K9jNJCZ420E:01", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 1, "BasicStep_closed", "Bàsico (cerrado)", 18.5, 26.6, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:02", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 2, "BasicStep_open", "Bàsico (abierto)", 27.5, 35.8, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:03", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 3, "BasicStep_closed_open_transition", "Cambio: cerrado-abierto", 36.8, 64.1, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:04", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 4, "BasicStep_walk_up_down", "Caminamos arriba/abajo", 65.1, 87.0, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:05", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 5, "PositionChange", "Cambio de posición", 87.9, 98.2, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:06", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 6, "PositionChange_with_turn", "Cambio de posición con vuelta", 99.2, 113.4, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:07", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 7, "DileQueNo", "Dile que no", 114.3, 127.8, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:08", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 8, "Guapea_basic", "Guapea (Abajo)", 128.7, 138.3, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:09", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 9, "Exhibela_and_ExhibelaDoble", "Exhibela / Exhibela doble", 139.2, 174.7, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:10", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 10, "Vacilala", "Vacilala", 175.7, 197.3, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:11", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 11, "PasealaPorAtras", "Paseala por atras", 198.2, 226.3, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:12", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 12, "Enchufla", "Enchufla", 227.3, 245.0, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:13", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 13, "EnchuflaDoble", "Enchufla doble", 246.0, 271.5, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:14", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 14, "EnchuflaTriple", "Enchufla triple", 272.4, 307.5, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:15", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 15, "Prima", "Prima", 308.4, 326.0, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:16", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 16, "PrimaConLaHermana", "Prima con la hermana", 327.0, 352.9, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:17", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 17, "PrimaConLaFamilia", "Prima con la familia", 353.9, 389.4, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:18", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 18, "ElUno", "El Uno", 390.4, 434.0, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:19", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 19, "ElUnoComplicado", "El uno complicado", 434.9, 497.6, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:20", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 20, "Setenta", "Setenta", 498.6, 535.9, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:21", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 21, "SetentaYUno", "Setenta y uno", 536.9, 571.9, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:22", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 22, "SetentaComplicado", "Setenta complicado", 572.8, 610.9, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:23", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 23, "Sombrero", "Sombrero", 611.9, 641.4, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:24", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 24, "SombreroDoble", "Sombrero doble", 642.4, 679.5, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:25", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 25, "SombreroComplicado", "Sombrero complicado", 680.4, 716.4, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:26", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 26, "Corona", "Corona", 717.4, 761.6, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:27", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 27, "CoronaDoble", "Corona doble", 762.6, 814.0, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:28", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 28, "Candado", "Candado", 815.0, 852.2, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:29", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 29, "CocaCola", "Coca-cola", 853.1, 874.9, None),
    YoutubeTrainingClip("yt:K9jNJCZ420E:30", "K9jNJCZ420E", "Yant y Polina (Poly Na)", 30, "Bayamo", "Bayamo", 875.8, 931.5, None),
    YoutubeTrainingClip("yt:ekuRErhF_l4:01", "ekuRErhF_l4", "jose lunares 2", 1, "Setenta", "Setenta", 14.4, 27.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:02", "ekuRErhF_l4", "jose lunares 2", 2, "SetentaComplicado", "70 Complicado", 28.15, 39.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:03", "ekuRErhF_l4", "jose lunares 2", 3, "SieteSetenta", "Siete Setenta", 40.15, 58.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:04", "ekuRErhF_l4", "jose lunares 2", 4, "Azuquita", "Azuquita", 60.15, 77.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:05", "ekuRErhF_l4", "jose lunares 2", 5, "SetentaNuevo", "70 Nuevo", 77.75, 93.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:06", "ekuRErhF_l4", "jose lunares 2", 6, "Consorte", "Consorte", 94.5, 111.45, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:07", "ekuRErhF_l4", "jose lunares 2", 7, "Noventa", "Noventa", 112.5, 132.0, Some("Familia del 70")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:08", "ekuRErhF_l4", "jose lunares 2", 8, "Sombrero", "Sombrero", 139.5, 147.5, Some("Algunos Sombreros")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:09", "ekuRErhF_l4", "jose lunares 2", 9, "SombreroDoble", "Sombrero Doble", 149.15, 161.0, Some("Algunos Sombreros")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:10", "ekuRErhF_l4", "jose lunares 2", 10, "JuanaLaCubana", "Juana La Cubana", 161.95, 177.0, Some("Algunos Sombreros")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:11", "ekuRErhF_l4", "jose lunares 2", 11, "SombreroDeManny", "Sombrero de Manny", 178.5, 195.0, Some("Algunos Sombreros")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:12", "ekuRErhF_l4", "jose lunares 2", 12, "Candado", "Candado", 203.5, 215.0, Some("Abrazando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:13", "ekuRErhF_l4", "jose lunares 2", 13, "Kentaky", "Kentaky", 215.75, 225.0, Some("Abrazando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:14", "ekuRErhF_l4", "jose lunares 2", 14, "LaHabana", "La Habana", 225.75, 242.0, Some("Abrazando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:15", "ekuRErhF_l4", "jose lunares 2", 15, "EnchuflaYPaseala", "Enchufla y Paseala", 248.5, 258.5, Some("Paseando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:16", "ekuRErhF_l4", "jose lunares 2", 16, "EnchuflaYPasealaPorArriba", "Enchufla y Paseala por Arriba", 259.35, 268.65, Some("Paseando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:17", "ekuRErhF_l4", "jose lunares 2", 17, "PaseaComplicado", "Pasea Complicado", 270.5, 290.0, Some("Paseando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:18", "ekuRErhF_l4", "jose lunares 2", 18, "PaseaPorElParque", "Pasea por el Parque", 291.15, 312.5, Some("Paseando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:19", "ekuRErhF_l4", "jose lunares 2", 19, "LaJenny", "La Jenny", 313.55, 331.0, Some("Paseando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:20", "ekuRErhF_l4", "jose lunares 2", 20, "Vacila", "Vacila", 336.72, 345.0, Some("Vacilando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:21", "ekuRErhF_l4", "jose lunares 2", 21, "VacilanLosDos", "Vacilan los dos", 345.95, 352.5, Some("Vacilando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:22", "ekuRErhF_l4", "jose lunares 2", 22, "EnchuflaYVacila", "Enchufla y Vacila", 353.35, 362.85, Some("Vacilando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:23", "ekuRErhF_l4", "jose lunares 2", 23, "EnchuflaYVacilanLosDos", "Enchufla y Vacilan los dos", 363.55, 374.0, Some("Vacilando")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:24", "ekuRErhF_l4", "jose lunares 2", 24, "Abrazala", "Abrazala", 381.5, 394.25, Some("A una mano (R to R)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:25", "ekuRErhF_l4", "jose lunares 2", 25, "Dedo", "Dedo", 395.5, 409.0, Some("A una mano (R to R)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:26", "ekuRErhF_l4", "jose lunares 2", 26, "Bayamo", "Bayamo", 410.5, 429.0, Some("A una mano (R to R)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:27", "ekuRErhF_l4", "jose lunares 2", 27, "Abanico", "Abanico", 435.68, 445.05, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:28", "ekuRErhF_l4", "jose lunares 2", 28, "Balsero", "Balsero", 445.75, 456.0, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:29", "ekuRErhF_l4", "jose lunares 2", 29, "Besito", "Besito", 457.15, 470.45, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:30", "ekuRErhF_l4", "jose lunares 2", 30, "Montana", "Montaña", 471.15, 484.0, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:31", "ekuRErhF_l4", "jose lunares 2", 31, "OchentaYCuatro_84", "84", 485.5, 498.85, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:32", "ekuRErhF_l4", "jose lunares 2", 32, "BacardiLimon", "Bacardí Limón", 500.5, 516.96, Some("Con dos manos (cruzadas)")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:33", "ekuRErhF_l4", "jose lunares 2", 33, "Bebe", "Bebé", 524.5, 552.0, Some("Con dos manos (cruzadas) Complicandolo")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:34", "ekuRErhF_l4", "jose lunares 2", 34, "BesitoComplicado", "Besito Complicado", 553.5, 574.0, Some("Con dos manos (cruzadas) Complicandolo")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:35", "ekuRErhF_l4", "jose lunares 2", 35, "MontanaComplicada", "Montaña Complicada", 576.5, 597.0, Some("Con dos manos (cruzadas) Complicandolo")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:36", "ekuRErhF_l4", "jose lunares 2", 36, "AbanicoComplicado", "Abanico Complicado", 598.5, 614.0, Some("Con dos manos (cruzadas) Complicandolo")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:37", "ekuRErhF_l4", "jose lunares 2", 37, "PonleSabor", "Ponle Sabor", 623.5, 640.0, Some("Figuras con Sabor")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:38", "ekuRErhF_l4", "jose lunares 2", 38, "MontanaSaboreada", "Montaña Saboreada", 641.75, 661.85, Some("Figuras con Sabor")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:39", "ekuRErhF_l4", "jose lunares 2", 39, "TresSabores", "Tres Sabores", 662.55, 683.45, Some("Figuras con Sabor")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:40", "ekuRErhF_l4", "jose lunares 2", 40, "Sabrosura", "Sabrosura", 684.5, 707.0, Some("Figuras con Sabor")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:41", "ekuRErhF_l4", "jose lunares 2", 41, "ElUno", "El Uno", 716.5, 729.85, Some("El Uno, El dos...")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:42", "ekuRErhF_l4", "jose lunares 2", 42, "ElDos", "El Dos", 730.5, 746.0, Some("El Uno, El dos...")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:43", "ekuRErhF_l4", "jose lunares 2", 43, "ElDoce", "El Doce", 747.5, 768.0, Some("El Uno, El dos...")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:44", "ekuRErhF_l4", "jose lunares 2", 44, "ElDedoDeLazaro", "El Dedo de Lázaro", 768.95, 797.0, Some("El Uno, El dos...")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:45", "ekuRErhF_l4", "jose lunares 2", 45, "Siete", "Siete", 802.8, 809.5, Some("Familiares del Siete")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:46", "ekuRErhF_l4", "jose lunares 2", 46, "SieteConCocaCola", "Siete con Coca-Cola", 810.15, 818.0, Some("Familiares del Siete")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:47", "ekuRErhF_l4", "jose lunares 2", 47, "SieteModerno", "Siete Moderno", 818.75, 827.5, Some("Familiares del Siete")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:48", "ekuRErhF_l4", "jose lunares 2", 48, "SieteLoco", "Siete Loco", 828.15, 848.0, Some("Familiares del Siete")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:49", "ekuRErhF_l4", "jose lunares 2", 49, "ElSuave", "El Suave", 848.95, 860.0, Some("Familiares del Siete")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:50", "ekuRErhF_l4", "jose lunares 2", 50, "EnchuflaYCocaCola", "Enclufla y Coca-Cola", 868.5, 885.0, Some("Algunas más")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:51", "ekuRErhF_l4", "jose lunares 2", 51, "Micaela", "Micaela", 886.95, 905.0, Some("Algunas más")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:52", "ekuRErhF_l4", "jose lunares 2", 52, "Registrala", "Registrala", 906.5, 922.0, Some("Algunas más")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:53", "ekuRErhF_l4", "jose lunares 2", 53, "ElNino", "El Niño", 922.95, 941.0, Some("Algunas más")),
    YoutubeTrainingClip("yt:ekuRErhF_l4:54", "ekuRErhF_l4", "jose lunares 2", 54, "Zambuca", "Zambuca", 942.5, 968.0, Some("Algunas más")),
  )

  /** Finished clips of the extra PromptHMR batches (Dance Dojo, further Library of Dance clips), registered from
    * /mocap/training_prompthmr/index.json after it is loaded (ExtraTrainingClips.registerFromIndex). Empty until then.
    */
  private var extraClips: Vector[YoutubeTrainingClip] = Vector.empty

  def Extra: Vector[YoutubeTrainingClip] = extraClips

  /** Replaces the registered extra clips; true when the set changed (the menus then need a rebuild). */
  def registerExtraClips(clips: Vector[YoutubeTrainingClip]): Boolean =
    val next = clips.filterNot(c => All.exists(_.id == c.id))
    if next == extraClips then false
    else
      extraClips = next
      true

  /** Every clip of the catalog: the static YouTube training clips, then the registered extra clips. */
  def catalog: Vector[YoutubeTrainingClip] = All ++ extraClips

  /** Training authors in display order. */
  def Authors: Vector[String] = catalog.map(_.author).distinct

  /** Every author of the Video menu: the Library of Dance takes first, then the training authors. */
  def MenuAuthors: Vector[String] = (CaptureTake.Authors ++ Authors).distinct

  def forAuthor(author: Option[String]): Vector[YoutubeTrainingClip] =
    author.map(_.trim).filter(_.nonEmpty) match
      case None    => catalog
      case Some(a) => catalog.filter(_.author.equalsIgnoreCase(a))

  def parse(menuValue: String): Option[YoutubeTrainingClip] =
    val v = Option(menuValue).map(_.trim).getOrElse("")
    if v.startsWith(MenuPrefix) then catalog.find(_.id == v) else None

  /** One group of the Figure menu: an author with its Library of Dance takes and its YouTube training clips. */
  final case class MenuGroup(author: String, takes: Vector[CaptureTake], clips: Vector[YoutubeTrainingClip])

  /** The Figure menu groups for an Author selection (None / empty / "All authors" = every author), in author order. */
  def menuGroups(author: Option[String]): Vector[MenuGroup] =
    val filter = author.map(_.trim).filter(a => a.nonEmpty && !a.equalsIgnoreCase("all") && !a.equalsIgnoreCase("all authors"))
    MenuAuthors.filter(a => filter.forall(_.equalsIgnoreCase(a))).map { a =>
      MenuGroup(a, CaptureTake.forAuthor(Some(a)), forAuthor(Some(a)))
    }.filter(g => g.takes.nonEmpty || g.clips.nonEmpty)

/** Pure time mapping for a YouTube background clip looped on [startSec, endSec]. */
object YoutubeClipLoop:
  /** Tolerance for the player's reported time (seconds). */
  val Epsilon: Double = 0.05

  /** The player reached (or passed) the clip end, or went before the clip start: seek back to startSec. */
  def needsLoop(currentTime: Double, clip: YoutubeTrainingClip): Boolean =
    currentTime.isNaN || currentTime + Epsilon >= clip.endSec || currentTime < clip.startSec - 1.0

  /** Wraps a playback time into [startSec, endSec): before the start or at/after the end goes back to startSec. */
  def wrap(time: Double, clip: YoutubeTrainingClip): Double =
    if time.isNaN || time.isInfinite then clip.startSec
    else if time < clip.startSec || time >= clip.endSec then clip.startSec
    else time

  /** Clamps a playback time into [startSec, endSec]. */
  def clamp(time: Double, clip: YoutubeTrainingClip): Double =
    if time.isNaN then clip.startSec else math.max(clip.startSec, math.min(clip.endSec, time))

  /** Progress of the clip in [0, 1] for a playback time. */
  def progress(time: Double, clip: YoutubeTrainingClip): Double =
    val d = clip.durationSec
    if d <= 0 then 0.0 else (clamp(time, clip) - clip.startSec) / d

  /** The studio's figure repeated: the beat jumped back (loop seam) while playing. */
  def figureRepeated(previousBeat: Double, beat: Double): Boolean =
    !previousBeat.isNaN && !beat.isNaN && beat < previousBeat - 1e-6

/** One generated 3D mocap asset entry in /mocap/training/index.json for a YouTube training clip. */
final case class TrainingMocapEntry(
    clipId: String,
    asset: String,
    durationSeconds: Double,
    fps: Double = 30.0,
    /** Source-video time (s) of the first mocap frame, when the index knows it (PromptHMR track start). */
    startSec: Option[Double] = None,
    /** Source-video time (s) just after the last mocap frame, when the index knows it (PromptHMR track end). */
    endSec: Option[Double] = None
)

/** Pure parser and CapturedFigure builder for /mocap/training/index.json (updated live as the GVHMR batch completes clips). */
object TrainingMocapIndex:
  val IndexUrl: String = "mocap/training/index.json"
  val DefaultSecondsPerCount: Double = 0.3125 // 192 BPM salsa default when clip has no per-clip beat calibration

  private val EntryPattern =
    """"(yt:[^"]+)"\s*:\s*\{([^}]*)\}""".r
  private val AssetPattern = """"asset"\s*:\s*"([^"]+)"""".r
  private val DurationPattern = """"durationSeconds"\s*:\s*([0-9]+(?:\.[0-9]+)?)""".r
  private val FpsPattern = """"fps"\s*:\s*([0-9]+(?:\.[0-9]+)?)""".r
  private val StartPattern = """"startSec"\s*:\s*([0-9]+(?:\.[0-9]+)?)""".r
  private val EndPattern   = """"endSec"\s*:\s*([0-9]+(?:\.[0-9]+)?)""".r

  /** Parses the index JSON produced by the GVHMR training batch script; invalid/empty input returns Map.empty. */
  def decode(json: String): Map[String, TrainingMocapEntry] =
    if json == null || json.trim.isEmpty then Map.empty
    else
      EntryPattern.findAllMatchIn(json).flatMap { m =>
        val clipId = m.group(1)
        val body = m.group(2)
        for
          assetM <- AssetPattern.findFirstMatchIn(body)
          durM   <- DurationPattern.findFirstMatchIn(body)
          dur    <- durM.group(1).toDoubleOption if dur > 0.0
        yield
          val fps = FpsPattern.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).filter(_ > 0.0).getOrElse(30.0)
          val start = StartPattern.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).filter(_ >= 0.0)
          val end   = EndPattern.findFirstMatchIn(body).flatMap(_.group(1).toDoubleOption).filter(e => e > start.getOrElse(0.0))
          clipId -> TrainingMocapEntry(clipId, assetM.group(1), dur, fps, start, end)
      }.toMap

  /** Builds a CapturedFigure for a YouTube training clip whose GVHMR GLB is available, looping over the whole clip. */
  def toCapturedFigure(clip: YoutubeTrainingClip, entry: TrainingMocapEntry, baseFigure: Figure): CapturedFigure =
    capturedFigure(clip, entry, baseFigure, coverWholeClip = false)

  /** Like [[toCapturedFigure]], but the loop covers the WHOLE clip: the count grid keeps about
    * [[DefaultSecondsPerCount]] per count, slightly stretched or squeezed so that a whole number of counts spans exactly
    * the clip duration. The bar-floored grid of [[toCapturedFigure]] dropped the last partial bar (e.g. 7.5 s of 8.04 s),
    * so the figure restarted before the clip (and its video) ended.
    */
  def toCapturedFigureCoveringClip(
      clip: YoutubeTrainingClip,
      entry: TrainingMocapEntry,
      baseFigure: Figure
  ): CapturedFigure =
    capturedFigure(clip, entry, baseFigure, coverWholeClip = true)

  /** Whole bars' worth of counts that cover the clip: whole bars only, because a captured figure can play at most
    * barsInClip whole bars. The count length is duration / counts, close to [[DefaultSecondsPerCount]].
    */
  def coveringCounts(durationSeconds: Double, countsPerBar: Int): Int =
    val perBar = math.max(1, countsPerBar)
    val bars   = math.max(1, math.ceil(durationSeconds / (perBar * DefaultSecondsPerCount) - 1e-9).toInt)
    bars * perBar

  private def capturedFigure(
      clip: YoutubeTrainingClip,
      entry: TrainingMocapEntry,
      baseFigure: Figure,
      coverWholeClip: Boolean
  ): CapturedFigure =
    val spc =
      if coverWholeClip then
        entry.durationSeconds / coveringCounts(entry.durationSeconds, baseFigure.counts).toDouble
      else math.min(DefaultSecondsPerCount, entry.durationSeconds / baseFigure.counts.toDouble)
    val motion = MotionClip(
      name = s"GVHMR: ${clip.author} · ${clip.menuLabel}",
      asset = entry.asset,
      durationSeconds = entry.durationSeconds,
      fps = entry.fps,
      source = CaptureSource.SmplxClothed
    )
    val binding = CaptureBinding(motion, firstCountAt = 0.0, secondsPerCount = spc, counts = baseFigure.counts)
    val totalCounts =
      if coverWholeClip then
        coveringCounts(entry.durationSeconds, baseFigure.counts)
      else math.max(baseFigure.counts, binding.barsInClip * baseFigure.counts)
    CapturedFigure(
      figure = baseFigure,
      binding = binding,
      controls = CaptureControls(countRange = Some(CountRange(1, totalCounts)), loop = true)
    )

/** PromptHMR clothed GLBs of the YouTube training clips (converted incrementally from the synced RunPod PromptHMR
  * results by prompthmr_convert/convert_prompthmr_batch.py). Same JSON layout as /mocap/training/index.json, so the
  * same parser reads it. Shown for a YouTube training clip when Body = PromptHMR (Clothed, Capture).
  */
object PromptHmrTrainingIndex:
  val IndexUrl: String = "mocap/training_prompthmr/index.json"

  def decode(json: String): Map[String, TrainingMocapEntry] = TrainingMocapIndex.decode(json)

  /** True when the Body dropdown asks for the PromptHMR reconstruction of a YouTube training clip. */
  def wantsPromptHmr(model: BodyModel): Boolean = model == BodyModel.PromptHmrClothedCapture

  /** The index a YouTube training clip is played from: PromptHMR when selected, otherwise the GVHMR training index.
    * Clips of the extra batches (Dance Dojo, further Library of Dance clips) have no GVHMR GLB, so they fall back to
    * their PromptHMR GLB under every body model. The training_84 clips keep the plain Body toggle.
    */
  def entryFor(
      clipId: String,
      model: BodyModel,
      gvhmr: Map[String, TrainingMocapEntry],
      promptHmr: Map[String, TrainingMocapEntry]
  ): Option[TrainingMocapEntry] =
    if wantsPromptHmr(model) then promptHmr.get(clipId)
    else gvhmr.get(clipId).orElse(promptHmr.get(clipId))

  /** True when the clip is shown from its PromptHMR GLB: PromptHMR selected, or an extra-batch clip without GVHMR GLB. */
  def showsPromptHmr(
      clipId: String,
      model: BodyModel,
      gvhmr: Map[String, TrainingMocapEntry]
  ): Boolean =
    wantsPromptHmr(model) || !gvhmr.contains(clipId)

  /** Label of the mocap source shown in the capture info line for a YouTube training clip. */
  def sourceLabel(model: BodyModel): String =
    if wantsPromptHmr(model) then BodyModel.PromptHmrClothedCapture.label else "GVHMR (Clothed, Capture)"

  /** Label of the mocap source shown for one clip (PromptHMR also for extra-batch clips shown via the fallback). */
  def sourceLabel(model: BodyModel, clipId: String, gvhmr: Map[String, TrainingMocapEntry]): String =
    if showsPromptHmr(clipId, model, gvhmr) then BodyModel.PromptHmrClothedCapture.label else "GVHMR (Clothed, Capture)"

/** Leaderboard / Followerboard identity of a YouTube training clip. A YouTube clip is its own figure: its boards are
  * keyed and titled by the clip (author, number, label), never by the Library of Dance take or DSL figure that was
  * selected before. The key starts with "yt:" so it can never equal a Library of Dance take label or a DSL figure name,
  * and it contains the clip id so clips with the same label (e.g. "Setenta" in both training videos) stay separate.
  */
object YoutubeClipBoard:
  def boardKey(clip: YoutubeTrainingClip): String =
    s"${clip.id} · ${clip.author} · ${clip.menuLabel}"

  /** The figure name the boards use: the YouTube clip's own key while a YouTube clip is shown, otherwise the
    * Library of Dance take label (capture-only take) or the DSL figure of the top bar.
    */
  def activeFigureName(
      youtubeClip: Option[YoutubeTrainingClip],
      captureActive: Boolean,
      take: CaptureTake,
      figureSel: String
  ): String =
    youtubeClip.map(boardKey).getOrElse(if captureActive && take.isCaptureOnly then take.label else figureSel)

  /** The clip a board key belongs to (None for Library of Dance takes and DSL figures). */
  def clipOfBoardKey(key: String): Option[YoutubeTrainingClip] =
    if key == null || !key.startsWith(YoutubeTrainingClips.MenuPrefix) then None
    else YoutubeTrainingClips.catalog.find(c => key == c.id || key.startsWith(c.id + " · "))

  def isYoutubeBoardKey(key: String): Boolean = key != null && key.startsWith(YoutubeTrainingClips.MenuPrefix)

  /** Title shown on the boards: "<Author> · <clip label>" for a YouTube clip key, otherwise the figure name itself. */
  def displayName(key: String): String =
    if !isYoutubeBoardKey(key) then key
    else
      val parts = key.split(" · ", 3)
      if parts.length == 3 then s"${parts(1)} · ${parts(2)}" else clipOfBoardKey(key).map(c => s"${c.author} · ${c.menuLabel}").getOrElse(key)

  /** Known starting Position and Handhold of a YouTube clip from the Studio bar's video filters (hand analysis /
    * category / label). Handhold "None" (closed embrace) is no hand-to-hand hold, so it yields None.
    */
  def knownStartState(clip: YoutubeTrainingClip): (Option[Position], Option[HandHold]) =
    val pos = StudioBarVideoFilter.positionsOf(clip).headOption.flatMap(p => Position.values.find(_.toString == p))
    val hold = StudioBarVideoFilter.handholdsOf(clip).headOption.filter(_ != StudioBarVideoFilter.NoneHold)
      .flatMap(HandHoldChoice.parse)
    (pos, hold)

  /** Gives a captured board of a YouTube clip its own known starting Position and Handhold (only where the board has
    * none), so the bar header shows the clip's own "Position, Handhold" instead of a foreign figure's.
    */
  def withKnownStartState(t: LeaderboardTable): LeaderboardTable =
    clipOfBoardKey(t.figureName) match
      case None => t
      case Some(clip) =>
        val (pos, hold) = knownStartState(clip)
        val rows =
          if hold.isEmpty || t.rows.isEmpty || t.rows.exists(_.handHold.isDefined) then t.rows
          else t.rows.updated(0, t.rows.head.copy(handHold = hold))
        val positions =
          if pos.isEmpty then t.barStartPositions
          else t.bars.map(b => b -> t.barStartPositions.get(b).flatten.orElse(pos)).toMap
        val marked = LeaderboardTable.markHandLevelChanges(LeaderboardTable.markHandHoldChanges(rows))
        t.copy(rows = marked, barStartHandHolds = LeaderboardTable.barStartHandHoldsOf(marked), barStartPositions = positions)

/** Couples the YouTube background clip to the 3D mocap clock. The target YouTube time is the clip start plus the
  * mocap clip time, scaled when the YouTube range and the GLB duration differ slightly (e.g. GVHMR drops the last
  * frame). Drift is corrected by seeking only when it exceeds [[DriftThresholdSec]], and not more often than every
  * [[CooldownSec]] while playing, so the player does not stutter. Paused, scrubbed and loop-seam corrections seek at once.
  */
object YoutubeClockSync:
  val DriftThresholdSec: Double = 0.35
  val CooldownSec: Double       = 0.9
  /** YouTube iframe API playback rates. */
  val SupportedRates: Vector[Double] = Vector(0.25, 0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0)

  /** Target YouTube time for a mocap clip time (seconds since the first mocap frame). */
  def targetTime(clip: YoutubeTrainingClip, mocapClipTime: Double, mocapDurationSec: Double): Double =
    val span = clip.durationSec
    val t    = if mocapClipTime.isNaN || mocapClipTime < 0 then 0.0 else mocapClipTime
    val scaled =
      if mocapDurationSec > 0 && span > 0 && math.abs(span - mocapDurationSec) > 1e-3 then t * span / mocapDurationSec
      else t
    math.max(clip.startSec, math.min(clip.endSec, clip.startSec + scaled))

  /** Playback speed of the 3D figure relative to the video's native tempo (bpm / sourceBpm). */
  def speedFactor(bpm: Double, sourceBpm: Double): Double =
    if sourceBpm <= 0 || bpm.isNaN || sourceBpm.isNaN then 1.0 else bpm / sourceBpm

  /** The supported YouTube playback rate closest to a speed factor. */
  def closestRate(factor: Double, available: Vector[Double] = SupportedRates): Double =
    val rates = if available.isEmpty then SupportedRates else available
    val f     = if factor.isNaN || factor <= 0 then 1.0 else factor
    rates.minBy(r => (math.abs(r - f), r))

  /** Signed drift: positive when the YouTube player is ahead of the target. */
  def drift(youtubeTime: Double, target: Double): Double =
    if youtubeTime.isNaN || target.isNaN then 0.0 else youtubeTime - target

  /** Whether the player must seek to the target now.
    * immediate: paused (incl. scrubbing) or right after a loop seam / restart, where any visible drift is corrected.
    */
  def needsSeek(
      youtubeTime: Double,
      target: Double,
      immediate: Boolean,
      secondsSinceLastSeek: Double,
      threshold: Double = DriftThresholdSec,
      cooldown: Double = CooldownSec
  ): Boolean =
    if youtubeTime.isNaN || target.isNaN then false
    else
      val d = math.abs(youtubeTime - target)
      if immediate then d > 0.04
      else d > threshold && (secondsSinceLastSeek.isNaN || secondsSinceLastSeek >= cooldown)
