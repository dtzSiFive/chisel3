// SPDX-License-Identifier: Apache-2.0

package chisel3

import chisel3.experimental.{requireIsChiselType, SourceInfo}
import chisel3.internal.{requireNoProbeTypeModifier, Builder}
import chisel3.properties.Property

/** Create a type whose hardware exists only when a layer is enabled.
  *
  * The color applies to every leaf of the type.
  * Hardware of a colored type is declared and connected like any other hardware.
  * It is present in a build exactly when its layer is enabled, and it never affects hardware outside that layer.
  *
  * {{{
  * object Debug extends layer.Layer(layer.LayerConfig.Extract())
  *
  * class Instruction extends Bundle {
  *   val opcode = UInt(7.W)
  *   val globalId = Colored(UInt(32.W), Debug)
  * }
  * }}}
  */
object Colored {

  /** Color a Chisel type with a layer.
    *
    * @param source the Chisel type to color
    * @param color the layer whose builds contain the hardware
    */
  def apply[T <: Data](source: => T, color: layer.Layer)(implicit sourceInfo: SourceInfo): T = {
    val prevId = Builder.idGen.value
    val data = source // should only evaluate source once
    requireIsChiselType(data)
    requireNoProbeTypeModifier(data, "Cannot color a Probe, color the probed type instead.")
    data match {
      case _: Property[_] => Builder.error("Cannot color a Property, only hardware types can be colored.")
      case _ => ()
    }
    val ret = if (!data.mustClone(prevId)) data else data.cloneTypeFull.asInstanceOf[T]
    // Remap the color if the user is using the ChiselStage --remap-layer option.
    val remapped = if (Builder.inContext) Builder.layerMap.getOrElse(color, color) else color
    if (remapped == layer.Layer.Root) {
      return ret
    }
    val joined = ret.specifiedLayerColor match {
      case None => remapped
      case Some(existing) =>
        layer.Layer.join(existing, remapped).getOrElse {
          Builder.error(
            s"Cannot color a type of color '${existing.fullName}' with '${remapped.fullName}', neither layer is nested in the other."
          )
          existing
        }
    }
    // Record the layer in the builder if we are in a builder context.
    if (Builder.inContext) {
      layer.addLayer(joined)
      Builder.usesLayerColors = true
    }
    ret.specifiedLayerColor = Some(joined)
    ret
  }
}
