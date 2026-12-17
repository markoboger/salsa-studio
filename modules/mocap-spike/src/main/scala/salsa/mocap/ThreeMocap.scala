package salsa.mocap

import org.scalajs.dom
import scala.scalajs.js
import scala.scalajs.js.annotation.*

// Minimal Three.js facades for the motion capture spike viewer (GLB loading and animation playback).

@js.native
@JSImport("three", "Object3D")
class Object3D() extends js.Object:
  val position: Vector3 = js.native
  val scale: Vector3 = js.native
  def add(objects: Object3D*): this.type = js.native
  def getObjectByName(name: String): js.UndefOr[Object3D] = js.native

@js.native
@JSImport("three", "Vector3")
class Vector3(var x: Double = js.native, var y: Double = js.native, var z: Double = js.native) extends js.Object:
  def set(x: Double, y: Double, z: Double): Vector3 = js.native

@js.native
@JSImport("three", "Scene")
class Scene() extends Object3D:
  var background: Color = js.native

@js.native
@JSImport("three", "Color")
class Color(value: js.Any) extends js.Object

@js.native
@JSImport("three", "PerspectiveCamera")
class PerspectiveCamera(fov: Double, initialAspect: Double, near: Double, far: Double) extends Object3D:
  var aspect: Double = js.native
  def lookAt(x: Double, y: Double, z: Double): Unit = js.native
  def updateProjectionMatrix(): Unit = js.native

@js.native
@JSImport("three", "WebGLRenderer")
class WebGLRenderer(params: js.Object) extends js.Object:
  val domElement: dom.html.Canvas = js.native
  def setSize(w: Double, h: Double): Unit = js.native
  def setPixelRatio(r: Double): Unit = js.native
  def render(scene: Scene, camera: PerspectiveCamera): Unit = js.native

@js.native
@JSImport("three", "HemisphereLight")
class HemisphereLight(sky: js.Any, ground: js.Any, intensity: Double) extends Object3D

@js.native
@JSImport("three", "DirectionalLight")
class DirectionalLight(color: js.Any, intensity: Double) extends Object3D

@js.native
@JSImport("three", "GridHelper")
class GridHelper(size: Double, divisions: Int) extends Object3D

@js.native
trait AnimationClip extends js.Object:
  val name: String = js.native
  val duration: Double = js.native

@js.native
trait AnimationAction extends js.Object:
  def play(): AnimationAction = js.native

@js.native
@JSImport("three", "AnimationMixer")
class AnimationMixer(root: Object3D) extends js.Object:
  def clipAction(clip: AnimationClip): AnimationAction = js.native
  def setTime(seconds: Double): AnimationMixer = js.native

@js.native
trait Gltf extends js.Object:
  val scene: Object3D = js.native
  val animations: js.Array[AnimationClip] = js.native

@js.native
@JSImport("three/examples/jsm/loaders/GLTFLoader.js", "GLTFLoader")
class GLTFLoader() extends js.Object:
  def loadAsync(url: String): js.Promise[Gltf] = js.native
