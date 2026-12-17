package salsa.figures

import salsa.dsl.*

/** Spike: figures danced by bodies captured from video (motion capture), bound to DSL figures.
  *
  * The basic step clip comes from the Library of Dance "Salsa - Basic" video (Nick and Melissa Enge,
  * https://www.libraryofdance.org/dances/salsa/bas/). The GLB is a local test asset and is not committed
  * (web/public/mocap is ignored). Count 1 and the dancers' tempo were estimated from the foot motion and can be tuned here.
  */
object CapturedFigures:

  val basicStepClip: MotionClip = MotionClip(
    name = "Library of Dance: Salsa - Basic",
    asset = "mocap/salsa_basic_capture.glb",
    durationSeconds = 11.29
  )

  /** The DSL's BasicStep, shown with the captured dancers: count 1 at 1.2 s, about 138 bpm in the video. */
  val basicStepCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(basicStepClip, firstCountAt = 1.2, secondsPerCount = 0.434)

  val all: List[CapturedFigure] = List(basicStepCapture)

  def byName(name: String): Option[CapturedFigure] = all.find(c => c.name == name || c.figure.name == name)
