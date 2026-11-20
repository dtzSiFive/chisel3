// SPDX-License-Identifier: Apache-2.0

package chiselTests

import chisel3._
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ColoredConstructorSpec extends AnyFlatSpec with Matchers {
  import ColoredSpec._

  behavior.of("The layer argument of UInt, SInt and Bool")

  it should "color the type like Colored does" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val io = IO(Output(new Bundle {
        val op = UInt(5.W)
        val meta = UInt(32.W, A)
        val delta = SInt(8.W, A.B)
        val flag = Bool(A)
      }))
      io := DontCare
    })
    chirrtl should include(
      "output io : { op : UInt<5>, meta : UInt<32> color A, delta : SInt<8> color A.B, flag : UInt<1> color A}"
    )
  }
}
