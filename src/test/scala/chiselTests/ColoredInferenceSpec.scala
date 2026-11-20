// SPDX-License-Identifier: Apache-2.0

package chiselTests

import chisel3._
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ColoredInferenceSpec extends AnyFlatSpec with Matchers {
  import ColoredSpec._

  behavior.of("The layer color of an expression")

  it should "be the join of its operands' colors when it declares hardware" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new Module {
      val a = IO(Input(Colored(UInt(8.W), A)))
      val b = IO(Input(Colored(UInt(8.W), A.B)))
      val u = IO(Input(UInt(8.W)))
      val sum = RegNext(a + u)
      val deep = WireInit(a & b)
      val bit = Wire(chiselTypeOf(a(0)))
      val plain = RegNext(u + 1.U)
      val sel = WireInit(Mux(a(0), u, 0.U))
      bit := a(0)
    })
    chirrtl should include("reg sum : UInt color A, clock")
    chirrtl should include("wire deep : UInt color A.B")
    chirrtl should include("wire bit : UInt<1> color A")
    chirrtl should include("reg plain : UInt, clock")
    chirrtl should include("wire sel : UInt color A")
  }

  it should "include the color of a dynamic index" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val idx = IO(Input(Colored(UInt(2.W), A)))
      val table = IO(Input(Vec(4, UInt(8.W))))
      val picked = WireInit(table(idx))
    })
    chirrtl should include("wire picked : UInt color A")
  }

  it should "color the emitted result type of an intrinsic by every leaf of its operands" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val in = IO(Input(new Inst))
      val u = IO(Input(UInt(8.W)))
      val size = chisel3.util.circt.SizeOf(in)
      val plain = chisel3.util.circt.SizeOf(u)
    })
    chirrtl should include("intrinsic(circt_sizeof : UInt<32> color A, in)")
    chirrtl should include("intrinsic(circt_sizeof : UInt<32>, u)")
  }

  it should "reject operands whose layers are not nested" in {
    val exc = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(
        new RawModule {
          val a = IO(Input(Colored(UInt(8.W), A)))
          val c = IO(Input(Colored(UInt(8.W), C)))
          val x = a + c
        },
        Array("--throw-on-first-error")
      )
    }
    exc.getMessage should include("Cannot combine values colored 'A' and 'C', neither layer is nested in the other.")
  }

  it should "leave designs without colors alone" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new Module {
      val u = IO(Input(UInt(8.W)))
      val r = RegNext(u + 1.U)
    })
    (chirrtl should not).include("color")
  }
}
