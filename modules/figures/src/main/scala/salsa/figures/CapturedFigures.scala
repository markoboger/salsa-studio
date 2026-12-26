package salsa.figures

import salsa.dsl.*

/** Spike: figures danced by bodies captured from video (motion capture), bound to DSL figures.
  *
  * Both clips come from the Library of Dance "Salsa - Basic" video (Nick and Melissa Enge,
  * https://www.libraryofdance.org/dances/salsa/bas/): a MediaPipe stand-in and the real RGB MoCap GVHMR reconstruction.
  * The GLBs are local test assets and are not committed (web/public/mocap is ignored). Count 1 and the dancers' tempo
  * of the GVHMR clip were measured from the dancers' foot motion (see gvhmrFirstCountAt); the stand-in keeps its first guess.
  */
object CapturedFigures:

  val basicStepClip: MotionClip = MotionClip(
    name = "Library of Dance: Salsa - Basic",
    asset = "mocap/salsa_basic_capture.glb",
    durationSeconds = 11.29
  )

  /** Frame rate of the video (NTSC 29.97 fps); GVHMR keeps every video frame. */
  val videoFps: Double = 30000.0 / 1001.0

  /** Frames of the GVHMR take 000000000_000000340 (projects/basic in RGB MoCap). */
  val gvhmrFrames: Int = 340

  /** The real GVHMR capture of both dancers (tools/mocap/build_gvhmr_capture.py): leader = person_0002 (Nick),
    * follower = person_0001 (Melissa), 52-bone rigs in the shared world of the video camera.
    */
  val basicStepGvhmrClip: MotionClip = MotionClip(
    name = "GVHMR: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_gvhmr_capture.glb",
    durationSeconds = (gvhmrFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Gvhmr
  )

  /** The DSL's BasicStep, shown with the captured dancers: count 1 at 1.2 s, about 138 bpm in the video. */
  val basicStepCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(basicStepClip, firstCountAt = 1.2, secondsPerCount = 0.434)

  /** Beat calibration of the GVHMR capture, measured from the leader's foot landings (tools/mocap/calibrate_gvhmr_beat.py):
    * the break steps (forward on 1, back on 5) of four bars give count 1 at 1.161 s and 0.3111 s per count (192.8 bpm;
    * break-step residual 36 ms RMS, the pelvis cycle of both dancers agrees: 0.310 / 0.308 s per count). The stand-in's
    * 1.2 s / 0.434 s (138 bpm) was a guess that is about 1.4 times too slow for this video.
    */
  val gvhmrFirstCountAt: Double    = 1.161
  val gvhmrSecondsPerCount: Double = 0.3111

  /** The DSL's BasicStep on the real GVHMR capture, with the measured beat. */
  val basicStepGvhmrCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(basicStepGvhmrClip, firstCountAt = gvhmrFirstCountAt, secondsPerCount = gvhmrSecondsPerCount)

  /** The GVHMR motion on the SMPL-X Neutral body model (skinned mesh, built by the RGB MoCap body-model export; the GLB
    * is a local asset in web/public/mocap). Same video frames, so the GVHMR beat calibration applies unchanged.
    */
  val basicStepSmplxClip: MotionClip = basicStepGvhmrClip.copy(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_gvhmr_smplx.glb",
    source = CaptureSource.Smplx
  )

  /** The GVHMR motion on the AMASS SMPL-H Neutral body model; same frames and beat calibration as the GVHMR rig. */
  val basicStepSmplhClip: MotionClip = basicStepGvhmrClip.copy(
    name = "GVHMR on AMASS SMPL-H Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_gvhmr_smplh.glb",
    source = CaptureSource.Smplh
  )

  /** The DSL's BasicStep on the SMPL-X Neutral body, with the measured GVHMR beat. */
  val basicStepSmplxCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepSmplxClip)

  /** The DSL's BasicStep on the AMASS SMPL-H Neutral body, with the measured GVHMR beat. */
  val basicStepSmplhCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepSmplhClip)

  /** The tempo the spike viewer starts at (Marko's practice baseline); the video's own tempo is the binding's sourceBpm. */
  val viewerDefaultBpm: Double = 138.0

  val all: List[CapturedFigure] = List(basicStepCapture, basicStepGvhmrCapture, basicStepSmplxCapture, basicStepSmplhCapture)

  /** The order the spike viewer offers them in: it opens the real GVHMR capture. */
  val viewerOrder: List[CapturedFigure] =
    List(basicStepGvhmrCapture, basicStepCapture, basicStepSmplxCapture, basicStepSmplhCapture)

  def byName(name: String): Option[CapturedFigure] = all.find(c => c.name == name || c.figure.name == name)

  def bySource(source: CaptureSource): List[CapturedFigure] = all.filter(_.clip.source == source)

  /** The BasicStep capture of a source (every source has exactly one), as the model switchers offer them. */
  def forSource(source: CaptureSource): CapturedFigure = source match
    case CaptureSource.StandIn      => basicStepCapture
    case CaptureSource.Gvhmr        => basicStepGvhmrCapture
    case CaptureSource.Smplx        => basicStepSmplxCapture
    case CaptureSource.Smplh        => basicStepSmplhCapture
    case CaptureSource.SmplxClothed => basicStepSmplxClothedCapture
    case CaptureSource.FlowHmrClothed => basicStepFlowHmrSmplxClothedCapture
    case CaptureSource.FlowHmrSmplh   => basicStepFlowHmrSmplhCapture
    case CaptureSource.PromptHmrClothed => basicStepPromptHmrSmplxClothedCapture

  /** The GVHMR Basic Step on the clothed SMPL-X Neutral bodies (salsa_basic_gvhmr_smplx_clothed.glb carries the same
    * LeaderCapture / FollowerCapture animations as the plain SMPL-X GLB), same frames and beat calibration.
    */
  val basicStepSmplxClothedClip: MotionClip = basicStepGvhmrClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )
  val basicStepSmplxClothedCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepSmplxClothedClip)

  /** FlowHMR Basic Step on clothed SMPL-X Neutral (with 30 animated finger joints & Foot Lock). */
  val basicStepFlowHmrSmplxClothedClip: MotionClip = basicStepGvhmrClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val basicStepFlowHmrSmplxClothedCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepFlowHmrSmplxClothedClip)

  /** PromptHMR Basic Step on clothed SMPL-X Neutral (tools/mocap/convert_prompthmr_to_salsa_glb.py + clothed pipeline). */
  val basicStepPromptHmrSmplxClothedClip: MotionClip = basicStepGvhmrClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val basicStepPromptHmrSmplxClothedCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepPromptHmrSmplxClothedClip)

  /** FlowHMR Basic Step on AMASS SMPL-H Neutral (with 30 animated finger joints & Foot Lock). */
  val basicStepFlowHmrSmplhClip: MotionClip = basicStepGvhmrClip.copy(
    name = "FlowHMR on AMASS SMPL-H Neutral: Library of Dance Salsa - Basic",
    asset = "mocap/salsa_basic_flowhmr_smplh.glb",
    source = CaptureSource.FlowHmrSmplh
  )
  val basicStepFlowHmrSmplhCapture: CapturedFigure = basicStepGvhmrCapture.withClip(basicStepFlowHmrSmplhClip)

  // ---------- Crossbody Lead (projects/crossbody_lead, source video 1HgVXEJC2Ps.mp4) ----------

  /** The figure's name in the viewer (the Figure menu, activeFigure). */
  val CrossbodyLeadName: String = "Crossbody Lead"

  /** Frames of the GVHMR take 000000000_000000379 (projects/crossbody_lead), one per video frame at 29.97 fps. */
  val crossbodyLeadFrames: Int = 379

  /** Beat calibration of the Crossbody Lead take (tools/mocap/calibrate_audio_beat.py,
    * salsa-gvhmr-work/salsa_crossbody_lead_gvhmr_beat.json). The Basic Step's foot-landing fit does not apply (the
    * crossbody's footwork and the couple's half turn per bar break its "a landing every 2 counts" model: residual
    * 236 ms), so the tempo and the beat grid come from the take's music: a spectral-flux onset comb over the source
    * audio gives 190.35 bpm (0.3152 s per count) with beats at 0.128 + n x 0.3152 s. Count 1 is the beat on which the
    * leader's left foot steps forward in his own facing: beats 3, 11, 19, 27 and 35 (one bar = 8 beats apart, the
    * leader's facing flipping by about 180 degrees each bar), i.e. count 1 at 1.074 s (5 of the 6 forward left steps vote for it); 4 whole bars fit the clip.
    */
  val crossbodyLeadFirstCountAt: Double    = 1.074
  val crossbodyLeadSecondsPerCount: Double = 0.3152

  /** The Crossbody Lead GVHMR motion on the SMPL-X Neutral body. */
  val crossbodyLeadSmplxClip: MotionClip = MotionClip(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - Crossbody Lead",
    asset = "mocap/salsa_crossbody_lead_gvhmr_smplx.glb",
    durationSeconds = (crossbodyLeadFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Smplx
  )

  /** The Crossbody Lead on the clothed SMPL-X Neutral bodies (hanging skirt, redesigned shoes). */
  val crossbodyLeadSmplxClothedClip: MotionClip = crossbodyLeadSmplxClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Crossbody Lead",
    asset = "mocap/salsa_crossbody_lead_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )

  /** The Crossbody Lead captures. The DSL has no Crossbody Lead figure yet, so the 8-count BasicStep figure carries
    * the count grid (CapturedFigure needs a figure of the binding's counts); the viewer names it CrossbodyLeadName.
    */
  val crossbodyLeadSmplxCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(crossbodyLeadSmplxClip, firstCountAt = crossbodyLeadFirstCountAt,
      secondsPerCount = crossbodyLeadSecondsPerCount)
  val crossbodyLeadSmplxClothedCapture: CapturedFigure = crossbodyLeadSmplxCapture.withClip(crossbodyLeadSmplxClothedClip)

  /** FlowHMR Crossbody Lead on clothed SMPL-X Neutral. */
  val crossbodyLeadFlowHmrSmplxClothedClip: MotionClip = crossbodyLeadSmplxClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Crossbody Lead",
    asset = "mocap/salsa_crossbody_lead_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val crossbodyLeadFlowHmrSmplxClothedCapture: CapturedFigure =
    crossbodyLeadSmplxCapture.withClip(crossbodyLeadFlowHmrSmplxClothedClip)

  /** PromptHMR Crossbody Lead on clothed SMPL-X Neutral; same frames and beat calibration as the GVHMR take of this video. */
  val crossbodyLeadPromptHmrSmplxClothedClip: MotionClip = crossbodyLeadSmplxClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Crossbody Lead",
    asset = "mocap/salsa_crossbody_lead_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val crossbodyLeadPromptHmrSmplxClothedCapture: CapturedFigure =
    crossbodyLeadSmplxCapture.withClip(crossbodyLeadPromptHmrSmplxClothedClip)

  /** The sources the Crossbody Lead take exists for. */
  val crossbodyLeadSources: Set[CaptureSource] = Set(CaptureSource.Smplx, CaptureSource.SmplxClothed)

  // ---------- Spot Turn (projects/spot_turn, source video rQDJl9ZlcwQ.mp4) ----------

  /** The Spot Turn figure name in the viewer (the Figure menu, activeFigure). */
  val SpotTurnName: String = "Spot Turn"

  /** Frames of the GVHMR take 000000000_000000265 (projects/spot_turn), one per video frame at 29.97 fps. */
  val spotTurnFrames: Int = 265

  /** Beat calibration of the Spot Turn take (tools/mocap/calibrate_audio_beat.py,
    * salsa-gvhmr-work/salsa_spot_turn_gvhmr_beat.json): 190.9 bpm (0.3143 s per count), count 1 at 1.069 s (beat 3,
    * 4 of 6 forward-left-step votes), 3 whole bars in the clip (Bar 1 Basic Step, Bar 2 Follower Spot Turn, Bar 3 Basic Step).
    */
  val spotTurnFirstCountAt: Double    = 1.069
  val spotTurnSecondsPerCount: Double = 0.3143

  val spotTurnSmplxClip: MotionClip = MotionClip(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - Spot Turn",
    asset = "mocap/salsa_spot_turn_gvhmr_smplx.glb",
    durationSeconds = (spotTurnFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Smplx
  )

  val spotTurnSmplxClothedClip: MotionClip = spotTurnSmplxClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Spot Turn",
    asset = "mocap/salsa_spot_turn_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )

  val spotTurnSmplxCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(spotTurnSmplxClip, firstCountAt = spotTurnFirstCountAt,
      secondsPerCount = spotTurnSecondsPerCount)
  val spotTurnSmplxClothedCapture: CapturedFigure = spotTurnSmplxCapture.withClip(spotTurnSmplxClothedClip)

  /** FlowHMR Spot Turn on clothed SMPL-X Neutral. */
  val spotTurnFlowHmrSmplxClothedClip: MotionClip = spotTurnSmplxClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Spot Turn",
    asset = "mocap/salsa_spot_turn_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val spotTurnFlowHmrSmplxClothedCapture: CapturedFigure =
    spotTurnSmplxCapture.withClip(spotTurnFlowHmrSmplxClothedClip)

  /** PromptHMR Spot Turn on clothed SMPL-X Neutral; same frames and beat calibration as the GVHMR take of this video. */
  val spotTurnPromptHmrSmplxClothedClip: MotionClip = spotTurnSmplxClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Spot Turn",
    asset = "mocap/salsa_spot_turn_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val spotTurnPromptHmrSmplxClothedCapture: CapturedFigure =
    spotTurnSmplxCapture.withClip(spotTurnPromptHmrSmplxClothedClip)

  // ---------- She Goes, He Goes, She Goes (projects/she_goes, source video 7uao70wkAYE.mp4) ----------

  /** The She Goes, He Goes, She Goes figure name in the viewer (the Figure menu, activeFigure). */
  val SheGoesName: String = "She Goes, He Goes, She Goes"

  /** Frames of the GVHMR take 000000000_000000317 (projects/she_goes), one per video frame at 29.97 fps. */
  val sheGoesFrames: Int = 317

  /** Beat calibration of the She Goes, He Goes, She Goes take (tools/mocap/calibrate_audio_beat.py,
    * salsa-gvhmr-work/salsa_she_goes_gvhmr_beat.json): 200.25 bpm (0.2996 s per count), count 1 at 1.053 s (beat 3,
    * the leader's first forward left break step; beat 2 at 0.753 s is still stationary), 3 whole bars in the clip
    * (Bar 1 Basic Step, Bar 2 She Goes, Bar 3 He Goes, She Goes).
    */
  val sheGoesFirstCountAt: Double    = 1.053
  val sheGoesSecondsPerCount: Double = 0.2996

  val sheGoesSmplxClip: MotionClip = MotionClip(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - She Goes, He Goes, She Goes",
    asset = "mocap/salsa_she_goes_gvhmr_smplx.glb",
    durationSeconds = (sheGoesFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Smplx
  )

  val sheGoesSmplxClothedClip: MotionClip = sheGoesSmplxClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - She Goes, He Goes, She Goes",
    asset = "mocap/salsa_she_goes_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )

  val sheGoesSmplxCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(sheGoesSmplxClip, firstCountAt = sheGoesFirstCountAt,
      secondsPerCount = sheGoesSecondsPerCount)
  val sheGoesSmplxClothedCapture: CapturedFigure = sheGoesSmplxCapture.withClip(sheGoesSmplxClothedClip)

  /** FlowHMR She Goes, He Goes, She Goes on clothed SMPL-X Neutral. */
  val sheGoesFlowHmrSmplxClothedClip: MotionClip = sheGoesSmplxClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - She Goes, He Goes, She Goes",
    asset = "mocap/salsa_she_goes_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val sheGoesFlowHmrSmplxClothedCapture: CapturedFigure =
    sheGoesSmplxCapture.withClip(sheGoesFlowHmrSmplxClothedClip)

  /** PromptHMR She Goes, He Goes, She Goes on clothed SMPL-X Neutral; same frames and beat calibration as the GVHMR take of this video. */
  val sheGoesPromptHmrSmplxClothedClip: MotionClip = sheGoesSmplxClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - She Goes, He Goes, She Goes",
    asset = "mocap/salsa_she_goes_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val sheGoesPromptHmrSmplxClothedCapture: CapturedFigure =
    sheGoesSmplxCapture.withClip(sheGoesPromptHmrSmplxClothedClip)

  // ---------- Behind-the-Back Hand Change, Spot Turn (projects/behind_the_back, source video hKbFzo9D75s.mp4) ----------

  /** The Behind-the-Back Hand Change, Spot Turn figure name in the viewer (the Figure menu, activeFigure). */
  val BehindTheBackSpotTurnName: String = "Behind-the-Back Hand Change, Spot Turn"

  /** Frames of the GVHMR take 000000000_000000362 (projects/behind_the_back), one per video frame at 29.97 fps. */
  val behindTheBackSpotTurnFrames: Int = 362

  /** Beat calibration of the Behind-the-Back Hand Change, Spot Turn take (tools/mocap/calibrate_audio_beat.py):
    * 201.3 bpm (0.2981 s per count), count 1 at 1.23 s, 4 whole bars in the clip.
    */
  val behindTheBackSpotTurnFirstCountAt: Double    = 1.23
  val behindTheBackSpotTurnSecondsPerCount: Double = 0.2981

  val behindTheBackSpotTurnSmplxClip: MotionClip = MotionClip(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - Behind-the-Back Hand Change, Spot Turn",
    asset = "mocap/salsa_behind_the_back_gvhmr_smplx.glb",
    durationSeconds = (behindTheBackSpotTurnFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Smplx
  )

  val behindTheBackSpotTurnSmplxClothedClip: MotionClip = behindTheBackSpotTurnSmplxClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Behind-the-Back Hand Change, Spot Turn",
    asset = "mocap/salsa_behind_the_back_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )

  val behindTheBackSpotTurnSmplxCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(behindTheBackSpotTurnSmplxClip, firstCountAt = behindTheBackSpotTurnFirstCountAt,
      secondsPerCount = behindTheBackSpotTurnSecondsPerCount)
  val behindTheBackSpotTurnSmplxClothedCapture: CapturedFigure =
    behindTheBackSpotTurnSmplxCapture.withClip(behindTheBackSpotTurnSmplxClothedClip)

  /** FlowHMR Behind-the-Back Hand Change, Spot Turn on clothed SMPL-X Neutral. */
  val behindTheBackSpotTurnFlowHmrSmplxClothedClip: MotionClip = behindTheBackSpotTurnSmplxClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Behind-the-Back Hand Change, Spot Turn",
    asset = "mocap/salsa_behind_the_back_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val behindTheBackSpotTurnFlowHmrSmplxClothedCapture: CapturedFigure =
    behindTheBackSpotTurnSmplxCapture.withClip(behindTheBackSpotTurnFlowHmrSmplxClothedClip)

  /** PromptHMR Behind-the-Back Hand Change, Spot Turn on clothed SMPL-X Neutral; same frames and beat calibration as the GVHMR take of this video. */
  val behindTheBackSpotTurnPromptHmrSmplxClothedClip: MotionClip = behindTheBackSpotTurnSmplxClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Behind-the-Back Hand Change, Spot Turn",
    asset = "mocap/salsa_behind_the_back_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val behindTheBackSpotTurnPromptHmrSmplxClothedCapture: CapturedFigure =
    behindTheBackSpotTurnSmplxCapture.withClip(behindTheBackSpotTurnPromptHmrSmplxClothedClip)

  // ---------- Inside Turn (projects/inside_turn, source video WOCDyNzcKp0.mp4) ----------

  /** The Inside Turn figure name in the viewer (the Figure menu, activeFigure). */
  val InsideTurnName: String = "Inside Turn"

  /** Frames of the GVHMR take 000000000_000000373 (projects/inside_turn), one per video frame at 29.97 fps. */
  val insideTurnFrames: Int = 373

  /** Beat calibration of the Inside Turn take (tools/mocap/calibrate_audio_beat.py):
    * 190.5 bpm (0.315 s per count), count 1 at 0.981 s, 4 whole bars in the clip.
    */
  val insideTurnFirstCountAt: Double    = 0.981
  val insideTurnSecondsPerCount: Double = 0.315

  val insideTurnSmplxClip: MotionClip = MotionClip(
    name = "GVHMR on SMPL-X Neutral: Library of Dance Salsa - Inside Turn",
    asset = "mocap/salsa_inside_turn_gvhmr_smplx.glb",
    durationSeconds = (insideTurnFrames - 1) / videoFps,
    fps = videoFps,
    source = CaptureSource.Smplx
  )

  val insideTurnSmplxClothedClip: MotionClip = insideTurnSmplxClip.copy(
    name = "GVHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Inside Turn",
    asset = "mocap/salsa_inside_turn_gvhmr_smplx_clothed.glb",
    source = CaptureSource.SmplxClothed
  )

  val insideTurnSmplxCapture: CapturedFigure =
    Figures.basicStep.capturedFrom(insideTurnSmplxClip, firstCountAt = insideTurnFirstCountAt,
      secondsPerCount = insideTurnSecondsPerCount)
  val insideTurnSmplxClothedCapture: CapturedFigure =
    insideTurnSmplxCapture.withClip(insideTurnSmplxClothedClip)

  /** FlowHMR Inside Turn on clothed SMPL-X Neutral. */
  val insideTurnFlowHmrSmplxClothedClip: MotionClip = insideTurnSmplxClip.copy(
    name = "FlowHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Inside Turn",
    asset = "mocap/salsa_inside_turn_flowhmr_smplx_clothed.glb",
    source = CaptureSource.FlowHmrClothed
  )
  val insideTurnFlowHmrSmplxClothedCapture: CapturedFigure =
    insideTurnSmplxCapture.withClip(insideTurnFlowHmrSmplxClothedClip)

  /** PromptHMR Inside Turn on clothed SMPL-X Neutral; same frames and beat calibration as the GVHMR take of this video. */
  val insideTurnPromptHmrSmplxClothedClip: MotionClip = insideTurnSmplxClip.copy(
    name = "PromptHMR on clothed SMPL-X Neutral: Library of Dance Salsa - Inside Turn",
    asset = "mocap/salsa_inside_turn_prompthmr_smplx_clothed.glb",
    source = CaptureSource.PromptHmrClothed
  )
  val insideTurnPromptHmrSmplxClothedCapture: CapturedFigure =
    insideTurnSmplxCapture.withClip(insideTurnPromptHmrSmplxClothedClip)

  /** The capture of a take on a source; a take the source lacks falls back to its Basic Step. */
  def forTake(source: CaptureSource, take: String): CapturedFigure = (source, take) match
    case (CaptureSource.Smplx, "crossbody-lead")                   => crossbodyLeadSmplxCapture
    case (CaptureSource.SmplxClothed, "crossbody-lead")            => crossbodyLeadSmplxClothedCapture
    case (CaptureSource.Smplx, "spot-turn")                        => spotTurnSmplxCapture
    case (CaptureSource.SmplxClothed, "spot-turn")                 => spotTurnSmplxClothedCapture
    case (CaptureSource.Smplx, "she-goes")                         => sheGoesSmplxCapture
    case (CaptureSource.SmplxClothed, "she-goes")                  => sheGoesSmplxClothedCapture
    case (CaptureSource.Smplx, "behind-the-back-spot-turn")        => behindTheBackSpotTurnSmplxCapture
    case (CaptureSource.SmplxClothed, "behind-the-back-spot-turn") => behindTheBackSpotTurnSmplxClothedCapture
    case (CaptureSource.Smplx, "inside-turn")                      => insideTurnSmplxCapture
    case (CaptureSource.SmplxClothed, "inside-turn")               => insideTurnSmplxClothedCapture
    case (CaptureSource.FlowHmrClothed, "crossbody-lead")            => crossbodyLeadFlowHmrSmplxClothedCapture
    case (CaptureSource.FlowHmrClothed, "spot-turn")                 => spotTurnFlowHmrSmplxClothedCapture
    case (CaptureSource.FlowHmrClothed, "she-goes")                  => sheGoesFlowHmrSmplxClothedCapture
    case (CaptureSource.FlowHmrClothed, "behind-the-back-spot-turn") => behindTheBackSpotTurnFlowHmrSmplxClothedCapture
    case (CaptureSource.FlowHmrClothed, "inside-turn")               => insideTurnFlowHmrSmplxClothedCapture
    case (CaptureSource.PromptHmrClothed, "crossbody-lead")            => crossbodyLeadPromptHmrSmplxClothedCapture
    case (CaptureSource.PromptHmrClothed, "spot-turn")                 => spotTurnPromptHmrSmplxClothedCapture
    case (CaptureSource.PromptHmrClothed, "she-goes")                  => sheGoesPromptHmrSmplxClothedCapture
    case (CaptureSource.PromptHmrClothed, "behind-the-back-spot-turn") => behindTheBackSpotTurnPromptHmrSmplxClothedCapture
    case (CaptureSource.PromptHmrClothed, "inside-turn")               => insideTurnPromptHmrSmplxClothedCapture
    case _                                                         => forSource(source)
