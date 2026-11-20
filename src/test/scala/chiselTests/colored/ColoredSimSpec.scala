// SPDX-License-Identifier: Apache-2.0

package chiselTests.colored

import chisel3._
import chisel3.layer.Layer
import chisel3.simulator.{LayerControl, Settings}
import chisel3.simulator.scalatest.ChiselSim
import circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import FixtureLayers._

/** A pipeline that tags every valid micro-op and checks, in the tag's layer, that tags leave in order.
  *
  * @param offset added to the expected tag, a nonzero value makes the check fail when it is present
  */
class TagChecker(color: Layer, offset: Int, n: Int = 3) extends Module {
  val in = IO(Input(new Bundle {
    val valid = Bool()
    val inst = new InstCore
  }))
  val out = IO(Output(new Bundle {
    val valid = Bool()
    val inst = new InstCore
  }))

  val nextGid = RegInit(Colored(UInt(32.W), color), 1.U(32.W))
  when(in.valid) {
    nextGid := nextGid + 1.U
  }

  val valids = RegInit(VecInit(Seq.fill(n)(false.B)))
  val uops = Reg(Vec(n, new Uop(color)))
  valids(0) := in.valid
  uops(0).inst := in.inst
  uops(0).gid := nextGid
  for (i <- 1 until n) {
    valids(i) := valids(i - 1)
    when(valids(i - 1)) {
      uops(i) := uops(i - 1)
    }
  }
  out.valid := valids(n - 1)
  out.inst := uops(n - 1).inst

  layer.block(color) {
    val expected = RegInit(1.U(32.W))
    when(valids(n - 1)) {
      expected := expected + 1.U
      assert(uops(n - 1).gid === expected + offset.U, "tags must leave in the order they were made")
    }
  }
}

/** One stage with a tag in a layer and a second tag in a layer nested under it, each checked in its own layer.
  *
  * @param offset added to the expected nested tag, a nonzero value makes the nested check fail when it is present
  */
class NestedChecker(offset: Int) extends Module {
  val in = IO(Input(new Bundle {
    val valid = Bool()
    val op = UInt(5.W)
  }))
  val out = IO(Output(new Bundle {
    val valid = Bool()
    val op = UInt(5.W)
  }))

  val nextGid = RegInit(Colored(UInt(32.W), Outer), 1.U(32.W))
  when(in.valid) {
    nextGid := nextGid + 1.U
  }

  val v = RegNext(in.valid, false.B)
  val r = Reg(new NestedInst(Outer, Outer.Inner))
  r.op := in.op
  r.gid := nextGid
  r.trace := nextGid(7, 0) ^ "h5a".U
  out.valid := v
  out.op := r.op

  layer.block(Outer) {
    val expected = RegInit(1.U(32.W))
    when(v) {
      expected := expected + 1.U
      assert(r.gid === expected, "tags must leave in the order they were made")
    }
    layer.block(Outer.Inner) {
      when(v) {
        assert(r.trace === (expected(7, 0) ^ "h5a".U) + offset.U, "the nested tag must follow the tag")
      }
    }
  }
}

/** These tests need a firtool that implements layer colors and are canceled otherwise. */
class ColoredSimSpec extends AnyFlatSpec with Matchers with ChiselSim {

  private def requireColoredFirtool(): Unit = {
    val supported =
      try {
        ChiselStage.emitSystemVerilog(new Stage(G))
        true
      } catch {
        case _: Throwable => false
      }
    assume(supported, "firtool does not implement layer colors")
  }

  /** Drive a few micro-ops through and check the uncolored outputs. */
  private def stimulus(dut: TagChecker): Unit = {
    val ops = Seq(3, 9, 0, 17, 30, 5)
    val expected = scala.collection.mutable.Queue.empty[Option[(Int, Int)]]
    // Three stages of delay before the first micro-op leaves.
    (0 until 3).foreach(_ => expected.enqueue(None))
    (ops.map(Some(_)) ++ Seq.fill(4)(None)).zipWithIndex.foreach { case (op, i) =>
      dut.in.valid.poke(op.isDefined.B)
      dut.in.inst.op.poke(op.getOrElse(0).U)
      dut.in.inst.pc.poke((0x100 + i).U)
      expected.enqueue(op.map(_ -> (0x100 + i)))
      expected.dequeue() match {
        case Some((o, pc)) =>
          dut.out.valid.expect(true.B)
          dut.out.inst.op.expect(o.U)
          dut.out.inst.pc.expect(pc.U)
        case None =>
          dut.out.valid.expect(false.B)
      }
      dut.clock.step()
    }
  }

  private val enabled = Settings.default[TagChecker].copy(verilogLayers = LayerControl.Enable(G))
  private val disabled = Settings.default[TagChecker].copy(verilogLayers = LayerControl.Enable())

  behavior.of("A colored tag carried through registers")

  it should "flow with the data when its layer is enabled" in {
    requireColoredFirtool()
    simulate(new TagChecker(G, offset = 0), settings = enabled)(stimulus)
  }

  it should "be checked by hardware in its layer when the layer is enabled" in {
    requireColoredFirtool()
    intercept[Exception] {
      simulate(new TagChecker(G, offset = 1), settings = enabled)(stimulus)
    }
  }

  it should "leave the uncolored outputs alone when its layer is not enabled" in {
    requireColoredFirtool()
    // The failing check is not present, so only the uncolored expectations are evaluated.
    simulate(new TagChecker(G, offset = 1), settings = disabled)(stimulus)
    simulate(new TagChecker(G, offset = 0), settings = disabled)(stimulus)
  }

  behavior.of("Tags in nested layers")

  private def nestedStimulus(dut: NestedChecker): Unit = {
    val ops = Seq(Some(4), None, Some(7), Some(1), None, Some(30))
    var last: Option[Int] = None
    ops.foreach { op =>
      dut.in.valid.poke(op.isDefined.B)
      dut.in.op.poke(op.getOrElse(0).U)
      dut.out.valid.expect(last.isDefined.B)
      last.foreach(o => dut.out.op.expect(o.U))
      dut.clock.step()
      last = op
    }
  }

  it should "each exist exactly when their own layer is enabled" in {
    requireColoredFirtool()
    val both = Settings.default[NestedChecker].copy(verilogLayers = LayerControl.Enable(Outer, Outer.Inner))
    val outerOnly = Settings.default[NestedChecker].copy(verilogLayers = LayerControl.Enable(Outer))
    val none = Settings.default[NestedChecker].copy(verilogLayers = LayerControl.Enable())
    simulate(new NestedChecker(offset = 0), settings = both)(nestedStimulus)
    intercept[Exception] {
      simulate(new NestedChecker(offset = 1), settings = both)(nestedStimulus)
    }
    // The failing check is in the nested layer, which is not enabled here.
    simulate(new NestedChecker(offset = 1), settings = outerOnly)(nestedStimulus)
    simulate(new NestedChecker(offset = 1), settings = none)(nestedStimulus)
  }

  behavior.of("A colored tag carried through registers")

  it should "behave the same in an inline layer" in {
    requireColoredFirtool()
    simulate(
      new TagChecker(GInline, offset = 0),
      settings = Settings.default[TagChecker].copy(verilogLayers = LayerControl.Enable(GInline))
    )(stimulus)
    intercept[Exception] {
      simulate(
        new TagChecker(GInline, offset = 1),
        settings = Settings.default[TagChecker].copy(verilogLayers = LayerControl.Enable(GInline))
      )(stimulus)
    }
    simulate(new TagChecker(GInline, offset = 1), settings = disabled)(stimulus)
  }
}
