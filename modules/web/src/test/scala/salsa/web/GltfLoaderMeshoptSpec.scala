package salsa.web

import org.scalatest.funsuite.AnyFunSuite
import salsa.web.three.GLTFLoader
import scala.scalajs.js

class GltfLoaderMeshoptSpec extends AnyFunSuite:

  test("GLTFLoader.attachMeshopt passes the decoder to setMeshoptDecoder and returns the loader"):
    var attached: js.Any = null
    val fakeLoader = js.Dynamic.literal()
    fakeLoader.setMeshoptDecoder = { (d: js.Any) =>
      attached = d
      fakeLoader
    }
    val fakeDecoder = js.Dynamic.literal(supported = true)
    val result = GLTFLoader.attachMeshopt(fakeLoader.asInstanceOf[js.Object], fakeDecoder.asInstanceOf[js.Object])
    assert(result eq fakeLoader.asInstanceOf[js.Object])
    assert(attached.asInstanceOf[js.Any] eq fakeDecoder.asInstanceOf[js.Any])
