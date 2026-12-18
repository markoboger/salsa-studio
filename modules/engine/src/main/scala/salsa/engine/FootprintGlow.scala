package salsa.engine

/** The two glow switches of the top bar (next to Edit / Speichern), both on by default:
  *  - nextStep ("Next Step"): the neon target ring around the next step's footprint.
  *  - steps ("Steps"): a subtle neon edge on every other numbered footprint (the planned ones, the stance print and the
  *    danced ones), in the bright version of the foot colour, clearly weaker than the next step's ring.
  * Switched off, the footprints stay visible and editable and the stance print keeps its dark fill: only the glow goes.
  */
final case class FootprintGlow(nextStep: Boolean = true, steps: Boolean = true):
  def encode: String = "v1;next=" + nextStep + ";steps=" + steps

object FootprintGlow:
  val Default: FootprintGlow = FootprintGlow()
  /** localStorage key of the switches. */
  val StorageKey: String = "salsa-studio:footprint-glow"

  /** The next step's ring: crisp line and soft halo opacity. */
  val NextRingOpacity: Double = 1.0
  val NextHaloOpacity: Double = 0.35
  /** The subtle edge of the other numbered prints: width (m) and opacity (planned and stance / danced). */
  val StepEdgeWidth: Double     = 0.003
  val StepEdgeOpacity: Double   = 0.45
  val DancedEdgeOpacity: Double = 0.25

  def parse(s: String): FootprintGlow =
    val fields = Option(s).getOrElse("").split(";").toList
    if !fields.headOption.contains("v1") then Default
    else
      def flag(name: String) = fields.collectFirst { case f if f.startsWith(name + "=") => f.drop(name.length + 1) }.flatMap(_.toBooleanOption)
      FootprintGlow(flag("next").getOrElse(true), flag("steps").getOrElse(true))

  /** Does this print get the next step's neon ring? */
  def nextRing(fp: Footprint, g: FootprintGlow): Boolean = fp.next && g.nextStep

  /** The opacity of the subtle neon edge of a numbered print that is not the next step (None: no edge). */
  def stepEdge(fp: Footprint, g: FootprintGlow): Option[Double] =
    if fp.next || !g.steps then None
    else Some(if fp.status == FootprintStatus.Completed && !fp.stance then DancedEdgeOpacity else StepEdgeOpacity)

/** How danced and upcoming footprints are told apart (FootprintView):
  *  - danced (completed) steps and the spot the foot stands on now (stance) are filled, dark and less transparent;
  *  - upcoming (planned) steps are outlines only, drawn with the footprint's strength as opacity, which grows the
  *    nearer the step is in the future (MotionFootprints.upcomingStrength for captures, Footprints.plannedStrength
  *    for the DSL figures).
  */
object FootprintStyle:
  /** Width (m) of the outline of an upcoming step. */
  val OutlineWidth: Double = 0.007

  def outlineOnly(fp: Footprint): Boolean = fp.status == FootprintStatus.Planned && !fp.stance

  def outlineOpacity(fp: Footprint): Double = math.max(0.15, math.min(1.0, fp.strength))

  /** Minimum opacity of a filled danced footprint. */
  val CompletedOpacity: Double = 0.8
