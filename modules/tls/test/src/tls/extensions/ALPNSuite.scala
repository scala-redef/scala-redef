package redef.tls.extensions

import utest.*

object ALPNSuite extends TestSuite:
  val tests = Tests:
    test("ALPN protocol identifiers retain their wire bytes"):
      import AlpnProtocol.*
      assert(HTTP_1_1.bytes.toList == List[Byte](0x68, 0x74, 0x74, 0x70, 0x2f, 0x31, 0x2e, 0x31))
      assert(HTTP_2.bytes.toList == List[Byte](0x68, 0x32))
      assert(HTTP_2_C.bytes.toList == List[Byte](0x68, 0x32, 0x63))
      assert(HTTP_3.bytes.toList == List[Byte](0x68, 0x33))
