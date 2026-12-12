package salsa.web

import org.scalajs.dom
import salsa.engine.music.SoundState

/** localStorage access for the sound settings. Storage can be unavailable (private mode, blocked site data); then the
  * defaults are used and nothing is saved, and the app keeps working.
  */
object SoundStorage:
  def load(): SoundState =
    try SoundState.restore(Option(dom.window.localStorage.getItem(SoundState.StorageKey)))
    catch case _: Throwable => SoundState.Default

  def save(s: SoundState): Unit =
    try dom.window.localStorage.setItem(SoundState.StorageKey, SoundState.encode(s))
    catch case _: Throwable => ()
