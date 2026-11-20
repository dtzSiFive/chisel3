// SPDX-License-Identifier: Apache-2.0

package chiselTests.colored

import chisel3._

import chisel3.experimental.BundleLiterals._
import chisel3.experimental.hierarchy.{instantiable, public, Definition, Instance}
import chisel3.layer.Layer
import chisel3.probe.{define, read, Probe, ProbeValue}
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import FixtureLayers._

// Shapes a designer reaches for around a colored bundle.
// Each is one module so that it can be measured alone.

class MemOfBundle(color: Layer) extends Module {
  val waddr, raddr = IO(Input(UInt(4.W)))
  val wen = IO(Input(Bool()))
  val wdata = IO(Input(new Uop(color)))
  val rdata = IO(Output(new Uop(color)))
  val mem = Mem(16, new Uop(color))
  when(wen) { mem(waddr) := wdata }
  rdata := mem(raddr)
}

class SyncMemOfBundle(color: Layer) extends Module {
  val waddr, raddr = IO(Input(UInt(4.W)))
  val wen = IO(Input(Bool()))
  val wdata = IO(Input(new Uop(color)))
  val rdata = IO(Output(new Uop(color)))
  val mem = SyncReadMem(16, new Uop(color))
  when(wen) { mem.write(waddr, wdata) }
  rdata := mem.read(raddr)
}

class MemOfTag(color: Layer) extends Module {
  val waddr, raddr = IO(Input(UInt(4.W)))
  val wen = IO(Input(Bool()))
  val wdata = IO(Input(Colored(UInt(32.W), color)))
  val rdata = IO(Output(Colored(UInt(32.W), color)))
  val mem = Mem(16, Colored(UInt(32.W), color))
  when(wen) { mem(waddr) := wdata }
  rdata := mem(raddr)
}

class AsUIntToBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(UInt(53.W)))
  out := in.asUInt
}

class AsUIntToColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(53.W), color)))
  out := in.asUInt
}

class AsTypeOfRoundTrip(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := in.asUInt.asTypeOf(new Uop(color))
}

class CatToBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(UInt(37.W)))
  out := Cat(in.gid, in.inst.op)
}

class MuxColoredUncoloredToColored(color: Layer) extends Module {
  val sel = IO(Input(Bool()))
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  out := Mux(sel, in.gid, 0.U)
}

class MuxColoredUncoloredToBase(color: Layer) extends Module {
  val sel = IO(Input(Bool()))
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(UInt(32.W)))
  out := Mux(sel, in.gid, 0.U)
}

class MuxColoredSelectToBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val a, b = IO(Input(UInt(5.W)))
  val out = IO(Output(UInt(5.W)))
  out := Mux(in.gid(0), a, b)
}

class MuxOfBundles(color: Layer) extends Module {
  val sel = IO(Input(Bool()))
  val a, b = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := Mux(sel, a, b)
}

class UtilQueue(color: Layer) extends Module {
  val enq = IO(Flipped(Decoupled(new Uop(color))))
  val deq = IO(Decoupled(new Uop(color)))
  deq <> Queue(enq, 4)
}

class UtilQueueSync(color: Layer) extends Module {
  val enq = IO(Flipped(Decoupled(new Uop(color))))
  val deq = IO(Decoupled(new Uop(color)))
  deq <> Queue(enq, 4, useSyncReadMem = true)
}

class UtilDecoupledWire(color: Layer) extends Module {
  val enq = IO(Flipped(Decoupled(new Uop(color))))
  val deq = IO(Decoupled(new Uop(color)))
  deq <> enq
}

class UtilPipe(color: Layer) extends Module {
  val enq = IO(Flipped(Valid(new Uop(color))))
  val deq = IO(Valid(new Uop(color)))
  deq := Pipe(enq, 2)
}

class UtilShiftRegister(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := ShiftRegister(in, 3)
}

class UtilRegEnable(color: Layer) extends Module {
  val en = IO(Input(Bool()))
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := RegEnable(in, en)
}

@scala.annotation.nowarn("cat=deprecation")
class BlackBoxPorts(color: Layer) extends Module {
  class BB extends BlackBox {
    val io = IO(new Bundle {
      val in = Input(new Uop(color))
      val out = Output(new Uop(color))
    })
  }
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  val bb = Module(new BB)
  bb.io.in := in
  out := bb.io.out
}

class ExtModulePorts(color: Layer) extends Module {
  class Ext extends ExtModule {
    val in = IO(Input(new Uop(color)))
    val out = IO(Output(new Uop(color)))
  }
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  val ext = Module(new Ext)
  ext.in := in
  out := ext.out
}

@instantiable
class DIStage(color: Layer) extends Module {
  @public val enq = IO(Input(new Uop(color)))
  @public val deq = IO(Output(new Uop(color)))
  val r = Reg(new Uop(color))
  r := enq
  deq := r
}

class DefinitionInstance(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  val defn = Definition(new DIStage(color))
  val i0 = Instance(defn)
  val i1 = Instance(defn)
  i0.enq := in
  i1.enq := i0.deq
  out := i1.deq
}

class TapChild(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  val r = Reg(new Uop(color))
  r := in
  out := r.inst
}

class BoringTapToColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  val gid = IO(Output(Colored(UInt(32.W), color)))
  val child = Module(new TapChild(color))
  child.in := in
  out := child.out
  gid := BoringUtils.tapAndRead(child.r.gid)
}

class BoringTapInLayer(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  val child = Module(new TapChild(color))
  child.in := in
  out := child.out
  layer.block(color) {
    val gid = BoringUtils.tapAndRead(child.r.gid)
    printf(p"tapped gid=$gid\n")
  }
}

class BoringBoreToColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  val gid = IO(Output(Colored(UInt(32.W), color)))
  val child = Module(new TapChild(color))
  child.in := in
  out := child.out
  gid := BoringUtils.bore(child.r.gid)
}

class ModuleInLayerBlock(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  out := in.inst
  layer.block(color) {
    val s = Module(new TapChild(color))
    s.in := in
  }
}

class ProbeOfColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val p = IO(Output(Probe(Colored(UInt(32.W), color))))
  val r = Reg(new Uop(color))
  r := in
  define(p, ProbeValue(r.gid))
}

class LayerProbeOfColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val p = IO(Output(Probe(UInt(32.W), color)))
  val r = Reg(new Uop(color))
  r := in
  layer.block(color) {
    define(p, ProbeValue(r.gid))
  }
}

class LayerBlockReturnsColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  val x = layer.block(color) {
    in.gid + 1.U
  }
  out := read(x)
}

class DriveColoredFromLayerBlock(color: Layer) extends Module {
  val in = IO(Input(new InstCore))
  val out = IO(Output(new Uop(color)))
  out.inst := in
  out.gid := 0.U
  layer.block(color) {
    val count = RegInit(0.U(32.W))
    count := count + 1.U
    out.gid := count
  }
}

class RegNextBundle(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := RegNext(in)
}

class RegNextLeaf(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  out := RegNext(in.gid)
}

class RegNextExpr(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  out := RegNext(in.gid + 1.U)
}

class WireInitLeaf(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  val w = WireInit(in.gid)
  out := w
}

class WireInitExpr(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  val w = WireInit(in.gid + 1.U)
  out := w
}

class ChiselTypeOfExpr(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(33.W), color)))
  val sum = in.gid +& 1.U
  val w = Wire(chiselTypeOf(sum))
  w := sum
  out := w
}

class VecInitLeaves(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val idx = IO(Input(UInt(1.W)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  val v = VecInit(Seq(in.gid, in.gid + 1.U))
  out := v(idx)
}

class VecColoredIndexToBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val table = IO(Input(Vec(4, UInt(8.W))))
  val out = IO(Output(UInt(8.W)))
  out := table(in.gid(1, 0))
}

class BundleLit(color: Layer) extends Module {
  val out = IO(Output(new Inst(color)))
  out := (new Inst(color)).Lit(_.op -> 3.U, _.gid -> 7.U)
}

class DontCareAndDefault(color: Layer) extends Module {
  val en = IO(Input(Bool()))
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  out := DontCare
  out.gid := 0.U
  when(en) { out := in }
}

class ConnectableOps(color: Layer) extends Module {
  val enq = IO(Flipped(Decoupled(new Uop(color))))
  val deq = IO(Decoupled(new Uop(color)))
  val mid = Wire(Decoupled(new Uop(color)))
  mid :<>= enq
  deq :<= mid
  deq :>= mid
}

class ConnectableGain(color: Layer) extends Module {
  val in = IO(Input(new Uop(Layer.root)))
  val out = IO(Output(new Uop(color)))
  out :#= in
}

class ConnectLoss(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(Layer.root)))
  out := in
}

object ShapeEnum extends ChiselEnum {
  val idle, busy, done = Value
}

class ColoredEnum(color: Layer) extends Module {
  val in = IO(Input(Colored(ShapeEnum(), color)))
  val out = IO(Output(Colored(ShapeEnum(), color)))
  val r = RegInit(Colored(ShapeEnum(), color), ShapeEnum.idle)
  r := in
  out := r
}

class ColoredAggregate(color: Layer) extends Module {
  val in = IO(Input(Colored(new InstCore, color)))
  val out = IO(Output(Colored(Vec(2, new InstCore), color)))
  val r = Reg(Colored(new InstCore, color))
  r := in
  out(0) := r
  out(1) := in
}

class ColoredConst(color: Layer) extends Module {
  val out = IO(Output(Colored(UInt(8.W), color)))
  val k = Wire(Const(Colored(UInt(8.W), color)))
  k := 3.U
  out := k
}

class ColoredClockReset(color: Layer) extends Module {
  val gclk = IO(Input(Colored(Clock(), color)))
  val grst = IO(Input(Colored(AsyncReset(), color)))
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  out := withClockAndReset(gclk, grst) {
    RegInit(Colored(UInt(32.W), color), 0.U(32.W))
  }
}

class ConstructorArgument(color: Layer) extends Module {
  class Meta extends Bundle {
    val op = UInt(5.W)
    val meta = UInt(32.W, color)
    val flag = Bool(color)
    val delta = SInt(8.W, color)
  }
  val in = IO(Input(new Meta))
  val out = IO(Output(new Meta))
  out := RegNext(in)
}

class QueueNames(color: Layer) extends Module {
  val a = IO(Flipped(Decoupled(UInt(32.W))))
  val b = IO(Decoupled(UInt(32.W)))
  val c = IO(Flipped(Decoupled(new Uop(color))))
  val d = IO(Decoupled(new Uop(color)))
  b <> Queue(a, 2)
  d <> Queue(c, 2)
}

/** A top with uncolored ports that carries the tag through library containers and a memory. */
class SimLib(color: Layer) extends Module {
  val in = IO(Input(new Bundle {
    val valid = Bool()
    val inst = new InstCore
    val deqReady = Bool()
    val raddr = UInt(4.W)
  }))
  val out = IO(Output(new Bundle {
    val enqReady = Bool()
    val qValid = Bool()
    val qInst = new InstCore
    val pipeValid = Bool()
    val pipeInst = new InstCore
    val srInst = new InstCore
    val memInst = new InstCore
  }))

  val nextGid = RegInit(Colored(UInt(32.W), color), 1.U(32.W))
  when(in.valid) {
    nextGid := nextGid + 1.U
  }

  val enq = Wire(Decoupled(new Uop(color)))
  enq.valid := in.valid
  enq.bits.inst := in.inst
  enq.bits.gid := nextGid
  out.enqReady := enq.ready

  val q = Queue(enq, 4)
  q.ready := in.deqReady
  out.qValid := q.valid
  out.qInst := q.bits.inst

  val v = Wire(Valid(new Uop(color)))
  v.valid := q.fire
  v.bits := q.bits
  val p = Pipe(v, 2)
  out.pipeValid := p.valid
  out.pipeInst := p.bits.inst

  val sr = ShiftRegister(p.bits, 2, p.valid)
  out.srInst := sr.inst

  val mem = Mem(16, new Uop(color))
  when(p.valid) {
    mem(p.bits.inst.pc(3, 0)) := p.bits
  }
  val rd = Wire(new Uop(color))
  rd := mem(in.raddr)
  out.memInst := rd.inst

  layer.block(color) {
    when(q.fire) {
      printf(p"q gid=${q.bits.gid} pc=${q.bits.inst.pc}\n")
    }
    when(p.valid) {
      printf(p"pipe gid=${p.bits.gid}\n")
    }
    printf(p"sr gid=${sr.gid} mem[${in.raddr}] gid=${rd.gid}\n")
  }
}

/** A memory of the bundle with a second write that updates only the tag. */
class SimMemField(color: Layer, tagOnlyWrite: Boolean) extends Module {
  val in = IO(Input(new Bundle {
    val wen = Bool()
    val tagWen = Bool()
    val waddr = UInt(4.W)
    val raddr = UInt(4.W)
    val inst = new InstCore
  }))
  val out = IO(Output(new InstCore))

  val nextGid = RegInit(Colored(UInt(32.W), color), 1.U(32.W))
  nextGid := nextGid + 1.U

  val mem = Mem(16, new Uop(color))
  when(in.wen) {
    val w = Wire(new Uop(color))
    w.inst := in.inst
    w.gid := nextGid
    mem(in.waddr) := w
  }
  if (tagOnlyWrite) {
    when(in.tagWen && !in.wen) {
      mem(in.waddr).gid := nextGid
    }
  }
  val rd = Wire(new Uop(color))
  rd := mem(in.raddr)
  out := rd.inst

  layer.block(color) {
    printf(p"mem[${in.raddr}] gid=${rd.gid} pc=${rd.inst.pc}\n")
  }
}

/** A memory read used directly, without a wire of the bundle type between the port and its users. */
class MemReadDirect(color: Layer) extends Module {
  val raddr = IO(Input(UInt(4.W)))
  val wen = IO(Input(Bool()))
  val wdata = IO(Input(new Uop(color)))
  val out = IO(Output(new InstCore))
  val mem = Mem(16, new Uop(color))
  when(wen) { mem(raddr) := wdata }
  val rd = mem(raddr)
  out := rd.inst
  layer.block(color) {
    printf(p"gid=${rd.gid}\n")
  }
}

/** Base hardware sized by the width of a bundle that has a colored field. */
class WidthSizesBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(UInt(in.getWidth.W)))
  out := Cat(in.inst.op, in.inst.pc)
}

/** A bundle literal with a colored field, flattened into uncolored hardware. */
class LitFlattenedToBase(color: Layer) extends Module {
  val out = IO(Output(UInt(37.W)))
  out := (new Inst(color)).Lit(_.op -> 3.U, _.gid -> 7.U).asUInt
}

/** Two queues whose payloads differ only in color. */
class QueueNamesLeaf(color: Layer) extends Module {
  val a = IO(Flipped(Decoupled(UInt(32.W))))
  val b = IO(Decoupled(UInt(32.W)))
  val c = IO(Flipped(Decoupled(Colored(UInt(32.W), color))))
  val d = IO(Decoupled(Colored(UInt(32.W), color)))
  d <> Queue(c, 2)
  b <> Queue(a, 2)
}

/** The size intrinsic over a bundle with a colored field, used by uncolored hardware. */
class SizeOfToBase(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(UInt(32.W)))
  out := chisel3.util.circt.SizeOf(in)
}

/** The size intrinsic over a bundle with a colored field, used by colored hardware. */
class SizeOfToColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(Colored(UInt(32.W), color)))
  out := chisel3.util.circt.SizeOf(in)
}

/** A value made in a layer block and carried on as colored hardware outside of it. */
class BlockResultColored(color: Layer) extends Module {
  val in = IO(Input(new Uop(color)))
  val out = IO(Output(new Uop(color)))
  val next = layer.coloredBlock(color) {
    val count = RegInit(0.U(32.W))
    count := count + 1.U
    in.gid + count
  }
  val r = Reg(new Uop(color))
  r := in
  r.gid := next
  out := r
}

/** The nearest spelling without colored hardware: the tag as a layer-colored probe field. */
class ProbeFieldToday(color: Layer) extends Module {
  class ProbeInst extends Bundle {
    val op = UInt(5.W)
    val meta = Probe(UInt(32.W), color)
  }
  val enq = IO(Input(new ProbeInst))
  val deq = IO(Output(new ProbeInst))
  val r = Reg(new ProbeInst)
  r := enq
  deq := r
}

/** Print the Scala values that elaboration-time code can compute from a colored type. */
object PrintScalaValues {
  def main(args: Array[String]): Unit = {
    import chisel3.reflect.DataMirror
    val uop = new Uop(G)
    val plain = new Uop(Layer.root)
    val tag = Colored(UInt(32.W), G)
    println(s"Uop(G).getWidth = ${uop.getWidth}")
    println(s"Uop(root).getWidth = ${plain.getWidth}")
    println(s"Uop(G).typeName = ${uop.typeName}")
    println(s"Colored(UInt(32.W), G).getWidth = ${tag.getWidth}")
    println(s"Colored(UInt(32.W), G).typeName = ${tag.typeName}")
    println(s"UInt(32.W).typeName = ${UInt(32.W).typeName}")
    println(s"Vec(4, Colored(UInt(8.W), G)).typeName = ${Vec(4, Colored(UInt(8.W), G)).typeName}")
    println(s"Uop(G).elements.keys = ${uop.elements.keys.mkString(",")}")
    println(s"checkTypeEquivalence(Uop(G), Uop(root)) = ${DataMirror.checkTypeEquivalence(uop, plain)}")
    println(s"collectColoredLeaves(Uop(G)) widths = ${DataMirror.collectColoredLeaves(uop).map(_._1.getWidth)}")
    println(s"Uop(G).toString = $uop")
    println(s"tag.toString = $tag")
    val lit = (new Inst(G)).Lit(_.op -> 3.U, _.gid -> 7.U)
    println(s"Inst(G) literal litValue = ${lit.litValue}")
  }
}

object ShapeFixtures {
  def fixtures: Seq[(String, () => RawModule)] = Seq(
    "MemOfBundle" -> (() => new MemOfBundle(G)),
    "SyncMemOfBundle" -> (() => new SyncMemOfBundle(G)),
    "MemOfTag" -> (() => new MemOfTag(G)),
    "AsUIntToBase" -> (() => new AsUIntToBase(G)),
    "AsUIntToColored" -> (() => new AsUIntToColored(G)),
    "AsTypeOfRoundTrip" -> (() => new AsTypeOfRoundTrip(G)),
    "CatToBase" -> (() => new CatToBase(G)),
    "MuxColoredUncoloredToColored" -> (() => new MuxColoredUncoloredToColored(G)),
    "MuxColoredUncoloredToBase" -> (() => new MuxColoredUncoloredToBase(G)),
    "MuxColoredSelectToBase" -> (() => new MuxColoredSelectToBase(G)),
    "MuxOfBundles" -> (() => new MuxOfBundles(G)),
    "UtilQueue" -> (() => new UtilQueue(G)),
    "UtilQueueSync" -> (() => new UtilQueueSync(G)),
    "UtilDecoupledWire" -> (() => new UtilDecoupledWire(G)),
    "UtilPipe" -> (() => new UtilPipe(G)),
    "UtilShiftRegister" -> (() => new UtilShiftRegister(G)),
    "UtilRegEnable" -> (() => new UtilRegEnable(G)),
    "BlackBoxPorts" -> (() => new BlackBoxPorts(G)),
    "ExtModulePorts" -> (() => new ExtModulePorts(G)),
    "DefinitionInstance" -> (() => new DefinitionInstance(G)),
    "BoringTapToColored" -> (() => new BoringTapToColored(G)),
    "BoringTapInLayer" -> (() => new BoringTapInLayer(G)),
    "BoringBoreToColored" -> (() => new BoringBoreToColored(G)),
    "ModuleInLayerBlock" -> (() => new ModuleInLayerBlock(G)),
    "ProbeOfColored" -> (() => new ProbeOfColored(G)),
    "LayerProbeOfColored" -> (() => new LayerProbeOfColored(G)),
    "LayerBlockReturnsColored" -> (() => new LayerBlockReturnsColored(G)),
    "DriveColoredFromLayerBlock" -> (() => new DriveColoredFromLayerBlock(G)),
    "RegNextBundle" -> (() => new RegNextBundle(G)),
    "RegNextLeaf" -> (() => new RegNextLeaf(G)),
    "RegNextExpr" -> (() => new RegNextExpr(G)),
    "WireInitLeaf" -> (() => new WireInitLeaf(G)),
    "WireInitExpr" -> (() => new WireInitExpr(G)),
    "ChiselTypeOfExpr" -> (() => new ChiselTypeOfExpr(G)),
    "VecInitLeaves" -> (() => new VecInitLeaves(G)),
    "VecColoredIndexToBase" -> (() => new VecColoredIndexToBase(G)),
    "BundleLit" -> (() => new BundleLit(G)),
    "DontCareAndDefault" -> (() => new DontCareAndDefault(G)),
    "ConnectableOps" -> (() => new ConnectableOps(G)),
    "ConnectableGain" -> (() => new ConnectableGain(G)),
    "ConnectLoss" -> (() => new ConnectLoss(G)),
    "ColoredEnum" -> (() => new ColoredEnum(G)),
    "ColoredAggregate" -> (() => new ColoredAggregate(G)),
    "ColoredConst" -> (() => new ColoredConst(G)),
    "ColoredClockReset" -> (() => new ColoredClockReset(G)),
    "ConstructorArgument" -> (() => new ConstructorArgument(G)),
    "QueueNames" -> (() => new QueueNames(G)),
    "MemReadDirect" -> (() => new MemReadDirect(G)),
    "WidthSizesBase" -> (() => new WidthSizesBase(G)),
    "LitFlattenedToBase" -> (() => new LitFlattenedToBase(G)),
    "QueueNamesLeaf" -> (() => new QueueNamesLeaf(G)),
    "ProbeFieldToday" -> (() => new ProbeFieldToday(G)),
    "BlockResultColored" -> (() => new BlockResultColored(G)),
    "SizeOfToBase" -> (() => new SizeOfToBase(G)),
    "SizeOfToColored" -> (() => new SizeOfToColored(G)),
    "SimLib" -> (() => new SimLib(G)),
    "SimLibRef" -> (() => new SimLib(Layer.root)),
    "SimMemWhole" -> (() => new SimMemField(G, tagOnlyWrite = false)),
    "SimMemWholeRef" -> (() => new SimMemField(Layer.root, tagOnlyWrite = false)),
    "SimMemField" -> (() => new SimMemField(G, tagOnlyWrite = true)),
    "SimMemFieldRef" -> (() => new SimMemField(Layer.root, tagOnlyWrite = true))
  )
}
