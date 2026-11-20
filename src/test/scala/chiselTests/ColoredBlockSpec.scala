// SPDX-License-Identifier: Apache-2.0

package chiselTests

import chisel3._
import chisel3.probe.Probe
import chisel3.testing.scalatest.FileCheck
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ColoredBlockSpec extends AnyFlatSpec with Matchers with FileCheck {
  import ColoredSpec._

  behavior.of("layer.coloredBlock")

  it should "return the value of the block as hardware colored with the layer" in {
    ChiselStage
      .emitCHIRRTL(new Module {
        val a = IO(Input(UInt(8.W)))
        val out = IO(Output(Colored(UInt(8.W), A)))
        val x = layer.coloredBlock(A) {
          val r = RegNext(a)
          r + 1.U
        }
        // The result is ordinary hardware and is used outside of the block.
        out := RegNext(x)
      })
      .fileCheck() {
        """|CHECK:      wire x : UInt color A
           |CHECK:      layerblock A :
           |CHECK-NEXT:   reg x_r : UInt, clock
           |CHECK:        connect x, _x_T
           |CHECK:      reg out_REG : UInt color A, clock
           |CHECK:      connect out, out_REG
           |""".stripMargin
      }
  }

  it should "color the result with the innermost layer of nested blocks" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val a = IO(Input(UInt(8.W)))
      val x = layer.coloredBlock(A.B) {
        a
      }
    })
    chirrtl should include("wire x : UInt<8> color A.B")
    chirrtl should include("layerblock A")
    chirrtl should include("layerblock B")
  }

  it should "reject a probe" in {
    val exc = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(
        new RawModule {
          val p = IO(Input(Probe(UInt(8.W))))
          val x = layer.coloredBlock(A) {
            p
          }
        },
        Array("--throw-on-first-error")
      )
    }
    exc.getMessage should include("cannot return a probe from a layer block as colored hardware")
  }
}
