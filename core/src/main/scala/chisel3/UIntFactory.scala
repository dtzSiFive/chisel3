// SPDX-License-Identifier: Apache-2.0

package chisel3

import chisel3.experimental.SourceInfo
import chisel3.internal.firrtl.ir.ULit
import firrtl.Utils

// This is currently a factory because both Bits and UInt inherit it.
trait UIntFactory {

  /** Create a UInt type with inferred width. */
  def apply(): UInt = apply(Width())

  /** Create a UInt port with specified width. */
  def apply(width: Width): UInt = new UInt(width)

  /** Create a UInt with the specified width whose hardware exists only when a layer is enabled.
    *
    * Equivalent to `Colored(UInt(width), color)`.
    */
  def apply(width: Width, color: layer.Layer)(implicit sourceInfo: SourceInfo): UInt = Colored(apply(width), color)

  /** Create a UInt literal with specified width. */
  protected[chisel3] def Lit(value: BigInt, width: Width): UInt = {
    val lit = ULit(value, width)
    val result = new UInt(lit.width)
    // Bind result to being an Literal
    lit.bindLitArg(result)
  }

}
