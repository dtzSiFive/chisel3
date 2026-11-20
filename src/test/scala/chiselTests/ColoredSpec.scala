// SPDX-License-Identifier: Apache-2.0

package chiselTests

import chisel3._
import chisel3.layer.{Layer, LayerConfig}
import chisel3.probe.Probe
import chisel3.properties.Property
import chisel3.reflect.DataMirror
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

object ColoredSpec {
  object A extends Layer(LayerConfig.Extract()) {
    object B extends Layer(LayerConfig.Extract())
  }
  object C extends Layer(LayerConfig.Extract())

  class Inst extends Bundle {
    val op = UInt(5.W)
    val gid = Colored(UInt(32.W), A)
  }
}

class ColoredSpec extends AnyFlatSpec with Matchers {
  import ColoredSpec._

  behavior.of("Colored")

  it should "emit a layer color on wires, registers and ports" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new Module {
      val in = IO(Input(Colored(UInt(8.W), A)))
      val out = IO(Output(Colored(SInt(4.W), A)))
      val w = Wire(Colored(Bool(), A))
      val r = Reg(Colored(UInt(8.W), A))
    })
    chirrtl should include("layer A, bind")
    chirrtl should include("input in : UInt<8> color A")
    chirrtl should include("output out : SInt<4> color A")
    chirrtl should include("wire w : UInt<1> color A")
    chirrtl should include("reg r : UInt<8> color A, clock")
  }

  it should "name a nested layer by its path" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val w = Wire(Colored(UInt(8.W), A.B))
    })
    chirrtl should include("layer B, bind")
    chirrtl should include("wire w : UInt<8> color A.B")
  }

  it should "color a field of a Bundle wherever the Bundle is used" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new Module {
      val enq = IO(Input(new Inst))
      val deq = IO(Output(new Inst))
      val r = Reg(new Inst)
      val v = Reg(Vec(2, new Inst))
      val w = Wire(chiselTypeOf(r))
      r := enq
      deq := r
    })
    chirrtl should include("input enq : { op : UInt<5>, gid : UInt<32> color A}")
    chirrtl should include("output deq : { op : UInt<5>, gid : UInt<32> color A}")
    chirrtl should include("reg r : { op : UInt<5>, gid : UInt<32> color A}, clock")
    chirrtl should include("reg v : { op : UInt<5>, gid : UInt<32> color A}[2], clock")
    chirrtl should include("wire w : { op : UInt<5>, gid : UInt<32> color A}")
    chirrtl should include("connect r, enq")
  }

  it should "color an aggregate as a whole" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val b = Wire(Colored(new Bundle { val x = UInt(1.W); val y = UInt(2.W) }, A))
      val v = Wire(Colored(Vec(4, UInt(8.W)), A))
      val e = Wire(Vec(4, Colored(UInt(8.W), A)))
    })
    chirrtl should include("wire b : { x : UInt<1>, y : UInt<2>} color A")
    chirrtl should include("wire v : UInt<8>[4] color A")
    chirrtl should include("wire e : UInt<8> color A[4]")
  }

  it should "keep the color through clones of a type and of hardware" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new Module {
      val t = Colored(UInt(8.W), A)
      val a = Wire(t)
      val b = Wire(t)
      val c = Wire(chiselTypeOf(a))
      val d = Wire(Output(t))
      val agg = Wire(Colored(new Bundle { val x = UInt(3.W) }, A))
      // A member of a colored aggregate is colored by the aggregate.
      val e = Wire(chiselTypeOf(agg.x))
      val f = RegNext(a)
      val g = WireInit(a)
    })
    chirrtl should include("wire a : UInt<8> color A")
    chirrtl should include("wire b : UInt<8> color A")
    chirrtl should include("wire c : UInt<8> color A")
    chirrtl should include("wire d : UInt<8> color A")
    chirrtl should include("wire e : UInt<3> color A")
    chirrtl should include("reg f : UInt color A, clock")
    chirrtl should include("wire g : UInt color A")
  }

  it should "keep the direction of the type it colors" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val io = IO(new Bundle {
        val a = Colored(Flipped(UInt(8.W)), A)
        val b = Flipped(Colored(UInt(8.W), A))
        val c = Colored(UInt(8.W), A)
      })
    })
    chirrtl should include("output io : { flip a : UInt<8> color A, flip b : UInt<8> color A, c : UInt<8> color A}")
  }

  it should "take the deeper of two nested layers" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val x = Wire(Colored(Colored(UInt(8.W), A), A.B))
      val y = Wire(Colored(Colored(UInt(8.W), A.B), A))
    })
    chirrtl should include("wire x : UInt<8> color A.B")
    chirrtl should include("wire y : UInt<8> color A.B")
  }

  it should "reject two layers that are not nested" in {
    val exc = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(
        new RawModule {
          val x = Wire(Colored(Colored(UInt(8.W), A), C))
        },
        Array("--throw-on-first-error")
      )
    }
    exc.getMessage should include("Cannot color a type of color 'A' with 'C', neither layer is nested in the other.")
  }

  it should "reject coloring a probe and accept a probe of colored hardware" in {
    val exc = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(
        new RawModule {
          val p = IO(Output(Colored(Probe(UInt(8.W)), A)))
        },
        Array("--throw-on-first-error")
      )
    }
    exc.getMessage should include("Cannot color a Probe, color the probed type instead.")

    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val p = IO(Output(Probe(Colored(UInt(8.W), A))))
    })
    chirrtl should include("output p : Probe<UInt<8> color A>")
  }

  it should "reject coloring a property" in {
    val exc = intercept[ChiselException] {
      ChiselStage.emitCHIRRTL(
        new RawModule {
          val p = IO(Output(Colored(Property[Int](), A)))
        },
        Array("--throw-on-first-error")
      )
    }
    exc.getMessage should include("Cannot color a Property, only hardware types can be colored.")
  }

  it should "combine with Const" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val k = Wire(Const(Colored(UInt(8.W), A)))
    })
    chirrtl should include("wire k : const UInt<8> color A")
  }

  it should "declare the layer of a type created outside of a module" in {
    val t = Colored(UInt(8.W), C)
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val w = Wire(t)
    })
    chirrtl should include("layer C, bind")
    chirrtl should include("wire w : UInt<8> color C")
  }

  it should "be a no-op for the root layer" in {
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val w = Wire(Colored(UInt(8.W), Layer.root))
    })
    chirrtl should include("wire w : UInt<8> @[")
    (chirrtl should not).include("color")
  }

  it should "emit connections between colored and uncolored hardware without checking them" in {
    // The flow of colors is checked by the FIRRTL compiler, which sees the colors of expressions.
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val a = IO(Input(UInt(8.W)))
      val b = IO(Output(Colored(UInt(8.W), A)))
      val c = IO(Output(UInt(8.W)))
      b := a
      c := b
      layer.block(A) {
        b := a +% 1.U
      }
    })
    chirrtl should include("connect b, a")
    chirrtl should include("connect c, b")
    chirrtl should include("layerblock A")
  }

  it should "show the color in the description of a type" in {
    Colored(UInt(8.W), A).toString should be("Colored[A]<UInt<8>>")
  }

  behavior.of("DataMirror")

  it should "report the layer color of hardware and of the members of colored aggregates" in {
    ChiselStage.emitCHIRRTL(new RawModule {
      val inst = Wire(new Inst)
      val agg = Wire(Colored(new Bundle { val x = UInt(1.W); val y = Colored(UInt(2.W), A.B) }, A))
      val vec = Wire(Colored(Vec(2, UInt(8.W)), A))
      DataMirror.getHardwareLayerColor(inst) should be(None)
      DataMirror.getHardwareLayerColor(inst.op) should be(None)
      DataMirror.getHardwareLayerColor(inst.gid) should be(Some(A))
      DataMirror.getHardwareLayerColor(agg) should be(Some(A))
      DataMirror.getHardwareLayerColor(agg.x) should be(Some(A))
      DataMirror.getHardwareLayerColor(agg.y) should be(Some(A.B))
      DataMirror.getHardwareLayerColor(vec(1)) should be(Some(A))
      DataMirror.collectColoredLeaves(inst) should be(Seq(inst.gid -> A))
      DataMirror.collectColoredLeaves(agg).toSet should be(Set(agg.x -> A, agg.y -> A.B))
      DataMirror.collectColoredLeaves(agg.x) should be(Seq(agg.x -> A))
      // The probe layer color is a separate thing.
      DataMirror.getLayerColor(inst.gid) should be(None)
    })
  }

  it should "report the colored leaves of a type that is not hardware" in {
    val t = new Inst
    DataMirror.collectColoredLeaves(t) should be(Seq(t.gid -> A))
    DataMirror.getHardwareLayerColor(t.gid) should be(Some(A))
    DataMirror.checkTypeEquivalence(Colored(UInt(8.W), A), UInt(8.W)) should be(true)
  }
}
