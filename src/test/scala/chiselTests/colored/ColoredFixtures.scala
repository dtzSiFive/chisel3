// SPDX-License-Identifier: Apache-2.0

package chiselTests.colored

import chisel3._
import chisel3.layer.{Layer, LayerConfig}
import circt.stage.ChiselStage
import java.nio.file.{Files, Paths}

/** Layers used by the colored hardware fixtures. */
object FixtureLayers {
  object G extends Layer(LayerConfig.Extract())
  object GInline extends Layer(LayerConfig.Inline)
  object Outer extends Layer(LayerConfig.Extract()) {
    object Inner extends Layer(LayerConfig.Extract())
    object InnerInline extends Layer(LayerConfig.Inline)
  }
}
import FixtureLayers._

/** An instruction whose tag exists only when a layer is enabled. */
class Inst(color: Layer) extends Bundle {
  val op = UInt(5.W)
  val gid = Colored(UInt(32.W), color)
}

/** One register stage carrying the instruction. */
class Stage(color: Layer) extends Module {
  val enq = IO(Input(new Inst(color)))
  val deq = IO(Output(new Inst(color)))
  val r = Reg(new Inst(color))
  r := enq
  deq := r
}

/** The uncolored part of a micro-op. */
class InstCore extends Bundle {
  val op = UInt(5.W)
  val pc = UInt(16.W)
}

/** A micro-op: a nested uncolored instruction and a colored tag beside it. */
class Uop(color: Layer) extends Bundle {
  val inst = new InstCore
  val gid = Colored(UInt(32.W), color)
}

/** A micro-op with a valid bit. */
class ValidUop(color: Layer) extends Bundle {
  val valid = Bool()
  val bits = new Uop(color)
}

/** A ready/valid micro-op channel. */
class UopChannel(color: Layer) extends Bundle {
  val valid = Output(Bool())
  val ready = Input(Bool())
  val bits = Output(new Uop(color))
}

/** A pipeline stage that also selects an uncolored field under the mixed bundle. */
class PipeStage(color: Layer) extends Module {
  val in = IO(Input(new ValidUop(color)))
  val out = IO(Output(new ValidUop(color)))
  val pc = IO(Output(UInt(16.W)))
  val r = Reg(new ValidUop(color))
  r := in
  out := r
  pc := r.bits.inst.pc
}

/** Stages chained through module boundaries. */
class Pipeline(color: Layer, n: Int = 3) extends Module {
  val in = IO(Input(new ValidUop(color)))
  val out = IO(Output(new ValidUop(color)))
  val pcs = IO(Output(Vec(n, UInt(16.W))))
  val stages = Seq.fill(n)(Module(new PipeStage(color)))
  stages.head.in := in
  stages.zip(stages.tail).foreach { case (a, b) => b.in := a.out }
  out := stages.last.out
  pcs := VecInit(stages.map(_.pc))
}

/** A queue whose storage is a vector of registers. */
class RegQueue(color: Layer, depth: Int = 4) extends Module {
  require(isPow2(depth))
  private def isPow2(x: Int) = (x & (x - 1)) == 0
  val enq = IO(Flipped(new UopChannel(color)))
  val deq = IO(new UopChannel(color))
  val w = BigInt(depth - 1).bitLength
  val ram = Reg(Vec(depth, new Uop(color)))
  val enqPtr = RegInit(0.U(w.W))
  val deqPtr = RegInit(0.U(w.W))
  val maybeFull = RegInit(false.B)
  val ptrMatch = enqPtr === deqPtr
  val empty = ptrMatch && !maybeFull
  val full = ptrMatch && maybeFull
  val doEnq = enq.valid && enq.ready
  val doDeq = deq.valid && deq.ready
  when(doEnq) {
    ram(enqPtr) := enq.bits
    enqPtr := enqPtr + 1.U
  }
  when(doDeq) {
    deqPtr := deqPtr + 1.U
  }
  when(doEnq =/= doDeq) {
    maybeFull := doEnq
  }
  deq.valid := !empty
  enq.ready := !full
  deq.bits := ram(deqPtr)
}

/** A reorder-buffer-like table: a vector of registers written and read by index. */
class Rob(color: Layer, n: Int = 8) extends Module {
  val w = BigInt(n - 1).bitLength
  val alloc = IO(Input(new ValidUop(color)))
  val allocIdx = IO(Input(UInt(w.W)))
  val commitIdx = IO(Input(UInt(w.W)))
  val commit = IO(Output(new ValidUop(color)))
  val entries = Reg(Vec(n, new Uop(color)))
  val valids = RegInit(VecInit(Seq.fill(n)(false.B)))
  when(alloc.valid) {
    entries(allocIdx) := alloc.bits
    valids(allocIdx) := true.B
  }
  commit.valid := valids(commitIdx)
  commit.bits := entries(commitIdx)
  when(valids(commitIdx)) {
    valids(commitIdx) := false.B
  }
}

/** Mixed connects under uncolored conditions: the control is written once. */
class WhenMixed(color: Layer) extends Module {
  val en = IO(Input(Bool()))
  val sel = IO(Input(Bool()))
  val a = IO(Input(new Uop(color)))
  val b = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  val r = Reg(new Uop(color))
  when(en) {
    r := a
  }.elsewhen(sel) {
    r := b
  }
  out := r
}

/** The tag is read where its layer is: a printf and an assertion in a layer block. */
class Reader(color: Layer) extends Module {
  val in = IO(Input(new ValidUop(color)))
  val out = IO(Output(new InstCore))
  val r = Reg(new ValidUop(color))
  r := in
  out := r.bits.inst
  layer.block(color) {
    when(r.valid) {
      printf(p"reader gid=${r.bits.gid} op=${r.bits.inst.op}\n")
    }
    assert(!r.valid || r.bits.gid =/= "hdeadbeef".U, "poisoned tag")
  }
}

/** An instruction with tags in a layer and in a layer nested under it. */
class NestedInst(outer: Layer, inner: Layer) extends Bundle {
  val op = UInt(5.W)
  val gid = Colored(UInt(32.W), outer)
  val trace = Colored(UInt(8.W), inner)
}

/** Nested colors: the deeper tag is derived from the shallower one. */
class NestedStage(outer: Layer, inner: Layer) extends Module {
  val enq = IO(Input(new NestedInst(outer, inner)))
  val deq = IO(Output(new NestedInst(outer, inner)))
  val r = Reg(new NestedInst(outer, inner))
  r := enq
  r.trace := enq.trace ^ enq.gid(7, 0)
  deq := r
  layer.block(outer) {
    printf(p"outer gid=${r.gid}\n")
    layer.block(inner) {
      printf(p"inner gid=${r.gid} trace=${r.trace}\n")
    }
  }
}

/** A top with uncolored ports only: the tag is made, carried and read inside. */
class SimTop(color: Layer) extends Module {
  val in = IO(Input(new Bundle {
    val valid = Bool()
    val inst = new InstCore
    val deqReady = Bool()
    val robIdx = UInt(3.W)
  }))
  val out = IO(Output(new Bundle {
    val valid = Bool()
    val inst = new InstCore
    val pcs = Vec(3, UInt(16.W))
    val robValid = Bool()
    val robInst = new InstCore
  }))

  // The tag source: a counter that exists only in the layer.
  val nextGid = RegInit(Colored(UInt(32.W), color), 1.U(32.W))
  when(in.valid) {
    nextGid := nextGid + 1.U
  }

  val u = Wire(new ValidUop(color))
  u.valid := in.valid
  u.bits.inst := in.inst
  u.bits.gid := nextGid

  val pipe = Module(new Pipeline(color))
  pipe.in := u
  out.pcs := pipe.pcs

  val q = Module(new RegQueue(color))
  q.enq.valid := pipe.out.valid
  q.enq.bits := pipe.out.bits
  q.deq.ready := in.deqReady
  out.valid := q.deq.valid
  out.inst := q.deq.bits.inst

  val rob = Module(new Rob(color))
  rob.alloc.valid := q.deq.valid && in.deqReady
  rob.alloc.bits := q.deq.bits
  rob.allocIdx := q.deq.bits.inst.pc(2, 0)
  rob.commitIdx := in.robIdx
  out.robValid := rob.commit.valid
  out.robInst := rob.commit.bits.inst

  layer.block(color) {
    when(q.deq.valid && in.deqReady) {
      printf(p"deq gid=${q.deq.bits.gid} pc=${q.deq.bits.inst.pc}\n")
    }
    when(rob.commit.valid) {
      printf(p"commit gid=${rob.commit.bits.gid} pc=${rob.commit.bits.inst.pc}\n")
    }
  }
}

/** A colored register reset to a literal narrower than the register. */
class RegInitNarrow(color: Layer) extends Module {
  val en = IO(Input(Bool()))
  val count = RegInit(Colored(UInt(32.W), color), 0.U)
  when(en) {
    count := count + 1.U
  }
  layer.block(color) {
    printf(p"count=$count\n")
  }
}

/** Emit each fixture as CHIRRTL into a directory. */
object EmitFixtures {
  def fixtures: Seq[(String, () => RawModule)] = Seq(
    "Stage" -> (() => new Stage(G)),
    "StageInline" -> (() => new Stage(GInline)),
    "Pipeline" -> (() => new Pipeline(G)),
    "RegQueue" -> (() => new RegQueue(G)),
    "Rob" -> (() => new Rob(G)),
    "WhenMixed" -> (() => new WhenMixed(G)),
    "Reader" -> (() => new Reader(G)),
    "ReaderInline" -> (() => new Reader(GInline)),
    "NestedStage" -> (() => new NestedStage(Outer, Outer.Inner)),
    "NestedStageInline" -> (() => new NestedStage(Outer, Outer.InnerInline)),
    "SimTop" -> (() => new SimTop(G)),
    "SimTopInline" -> (() => new SimTop(GInline)),
    // The uncolored reference: the tag is ordinary hardware and its readers are in the base.
    "SimTopRef" -> (() => new SimTop(Layer.root)),
    "RegInitNarrow" -> (() => new RegInitNarrow(G))
  )

  def main(args: Array[String]): Unit = {
    val dir = Paths.get(args.headOption.getOrElse("colored-fixtures"))
    Files.createDirectories(dir)
    val only = args.drop(1).toSet
    (fixtures ++ ShapeFixtures.fixtures).filter { case (name, _) => only.isEmpty || only(name) }.foreach {
      case (name, gen) =>
        val result =
          try { ChiselStage.emitCHIRRTL(gen()) }
          catch { case e: Throwable => s"; CHISEL ERROR\n; ${e.toString.replace("\n", "\n; ")}\n" }
        Files.write(dir.resolve(s"$name.fir"), result.getBytes)
        println(s"wrote $name${if (result.startsWith("; CHISEL ERROR")) " (CHISEL ERROR)" else ""}")
    }
  }
}
