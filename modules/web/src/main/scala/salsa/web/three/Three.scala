package salsa.web.three

import org.scalajs.dom
import scala.scalajs.js
import scala.scalajs.js.annotation.*

// Minimal Scala.js facades for the parts of Three.js the scene uses.

@js.native
@JSImport("three", "Vector3")
class Vector3(var x: Double = js.native, var y: Double = js.native, var z: Double = js.native) extends js.Object:
  def set(x: Double, y: Double, z: Double): Vector3 = js.native
  def copy(v: Vector3): Vector3                    = js.native

@js.native
@JSImport("three", "Quaternion")
class Quaternion() extends js.Object:
  def setFromUnitVectors(from: Vector3, to: Vector3): Quaternion = js.native
  def copy(q: Quaternion): Quaternion                            = js.native
  def invert(): Quaternion                                       = js.native
  def premultiply(q: Quaternion): Quaternion                     = js.native
  def multiply(q: Quaternion): Quaternion                        = js.native
  def setFromAxisAngle(axis: Vector3, angle: Double): Quaternion = js.native

@js.native
@JSImport("three", "Euler")
class Euler() extends js.Object:
  var x: Double = js.native
  var y: Double = js.native
  var z: Double = js.native

@js.native
@JSImport("three", "Object3D")
class Object3D() extends js.Object:
  var name: String            = js.native
  val position: Vector3       = js.native
  val rotation: Euler         = js.native
  val quaternion: Quaternion  = js.native
  val scale: Vector3          = js.native
  var castShadow: Boolean     = js.native
  var visible: Boolean        = js.native
  var receiveShadow: Boolean  = js.native
  def add(objects: Object3D*): this.type = js.native
  def remove(objects: Object3D*): this.type = js.native
  /** The first descendant (or this object) with that name, undefined when there is none. */
  def getObjectByName(name: String): js.UndefOr[Object3D] = js.native
  def traverse(callback: js.Function1[Object3D, Unit]): Unit = js.native

@js.native
@JSImport("three", "Group")
class Group() extends Object3D

@js.native
@JSImport("three", "Color")
class Color(value: js.Any) extends js.Object

@js.native
@JSImport("three", "Scene")
class Scene() extends Object3D:
  var background: Color = js.native

@js.native
@JSImport("three", "PerspectiveCamera")
class PerspectiveCamera(fov: Double, aspectRatio: Double, near: Double, far: Double) extends Object3D:
  var aspect: Double                = js.native
  def updateProjectionMatrix(): Unit = js.native

@js.native
@JSImport("three", "BufferGeometry")
class BufferGeometry() extends js.Object:
  def getAttribute(name: String): BufferAttribute = js.native
  def computeVertexNormals(): Unit               = js.native

@js.native
@JSImport("three", "BufferAttribute")
class BufferAttribute() extends js.Object:
  def count: Int                                                = js.native
  def getX(index: Int): Double                                  = js.native
  def getY(index: Int): Double                                  = js.native
  def getZ(index: Int): Double                                  = js.native
  def setXYZ(index: Int, x: Double, y: Double, z: Double): this.type = js.native
  var needsUpdate: Boolean                                      = js.native

@js.native
@JSImport("three", "CapsuleGeometry")
class CapsuleGeometry(radius: Double, length: Double, capSegments: Int, radialSegments: Int) extends BufferGeometry

@js.native
@JSImport("three", "SphereGeometry")
class SphereGeometry(radius: Double, widthSegments: Int, heightSegments: Int) extends BufferGeometry

@js.native
@JSImport("three", "BoxGeometry")
class BoxGeometry(width: Double, height: Double, depth: Double) extends BufferGeometry

@js.native
@JSImport("three", "CylinderGeometry")
class CylinderGeometry(
    radiusTop: Double, radiusBottom: Double, height: Double, radialSegments: Int, heightSegments: Int,
    openEnded: Boolean, thetaStart: Double, thetaLength: Double
) extends BufferGeometry

@js.native
@JSImport("three", "PlaneGeometry")
class PlaneGeometry(width: Double, height: Double) extends BufferGeometry

@js.native
@JSImport("three", "ConeGeometry")
class ConeGeometry(radius: Double, height: Double, radialSegments: Int) extends BufferGeometry

@js.native
@JSImport("three", "Material")
class Material() extends js.Object

@js.native
@JSImport("three", "MeshStandardMaterial")
class MeshStandardMaterial(parameters: js.Object) extends Material

@js.native
@JSImport("three", "MeshBasicMaterial")
class MeshBasicMaterial(parameters: js.Object) extends Material

/** A texture whose image is an HTML video element (refreshed when the video presents a new frame). */
@js.native
@JSImport("three", "VideoTexture")
class VideoTexture(video: dom.html.Video) extends js.Object:
  var colorSpace: String = js.native
  def dispose(): Unit    = js.native

@js.native
@JSImport("three", "Mesh")
class Mesh(geometry: BufferGeometry, material: Material) extends Object3D

@js.native
@JSImport("three", "GridHelper")
class GridHelper(size: Double, divisions: Int, colorCenterLine: js.Any, colorGrid: js.Any) extends Object3D

@js.native
@JSImport("three", "HemisphereLight")
class HemisphereLight(skyColor: js.Any, groundColor: js.Any, intensity: Double) extends Object3D

@js.native
@JSImport("three", "DirectionalLight")
class DirectionalLight(color: js.Any, intensity: Double) extends Object3D

@js.native
@JSImport("three", "WebGLRenderer")
class WebGLRenderer(parameters: js.Object) extends js.Object:
  val domElement: dom.HTMLCanvasElement                          = js.native
  def setSize(width: Double, height: Double): Unit               = js.native
  def setPixelRatio(ratio: Double): Unit                         = js.native
  def render(scene: Scene, camera: PerspectiveCamera): Unit      = js.native
  def setAnimationLoop(callback: js.Function1[Double, Unit]): Unit = js.native

@js.native
@JSImport("three/examples/jsm/controls/OrbitControls.js", "OrbitControls")
class OrbitControls(camera: PerspectiveCamera, element: dom.HTMLElement) extends js.Object:
  val target: Vector3          = js.native
  var enableDamping: Boolean   = js.native
  def update(): Boolean        = js.native

// ---- motion capture (GLB clips), as in the mocap spike's ThreeMocap ----

/** An animation of a GLB (one per captured dancer). */
@js.native
trait AnimationClip extends js.Object:
  val name: String = js.native
  val duration: Double = js.native

@js.native
trait AnimationAction extends js.Object:
  def play(): AnimationAction = js.native

/** Plays clips on the objects below root; the studio sets its time directly from the unified count clock (setTime). */
@js.native
@JSImport("three", "AnimationMixer")
class AnimationMixer(root: Object3D) extends js.Object:
  def clipAction(clip: AnimationClip): AnimationAction = js.native
  def setTime(seconds: Double): AnimationMixer = js.native

/** A loaded glTF asset: its scene and its animations. */
@js.native
trait Gltf extends js.Object:
  val scene: Object3D = js.native
  val animations: js.Array[AnimationClip] = js.native

@js.native
@JSImport("three/examples/jsm/libs/meshopt_decoder.module.js", "MeshoptDecoder")
object MeshoptDecoder extends js.Object

@js.native
@JSImport("three/examples/jsm/loaders/GLTFLoader.js", "GLTFLoader")
class GLTFLoader() extends js.Object:
  def setMeshoptDecoder(decoder: js.Object): this.type = js.native
  def loadAsync(url: String): js.Promise[Gltf] = js.native

object GLTFLoader:
  /** Attaches a Meshopt decoder to a loader instance (factored for unit testing without DOM/Three). */
  def attachMeshopt[L <: js.Object](loader: L, decoder: js.Object): L =
    loader.asInstanceOf[js.Dynamic].setMeshoptDecoder(decoder).asInstanceOf[L]

  /** Creates a GLTFLoader with MeshoptDecoder attached so EXT_meshopt_compression GLBs load seamlessly. */
  def withMeshopt(): GLTFLoader = attachMeshopt(GLTFLoader(), MeshoptDecoder)

/** Axis-aligned box (bounding boxes of skinned bodies in headless checks). */
@js.native
@JSImport("three", "Box3")
class Box3() extends js.Object
