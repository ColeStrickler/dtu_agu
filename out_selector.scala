package agu

import chisel3._
import chisel3.util._

// Condition codes retain their original MMIO encoding. Both branches emit the
// same number of statements; with two banks, conditional branches emit one each.
class OutSelector(loopCount: Int, bankCount: Int, bitwidth: Int) extends Module {
  val io = IO(new Bundle {
    val usedOutStatements = Input(UInt(2.W))
    val outStatementsPerCond = Input(UInt(2.W))
    val loopIndices = Input(Vec(loopCount, UInt(bitwidth.W)))
    val loopBounds = Input(Vec(loopCount, UInt(bitwidth.W)))
    val conditionedIndices = Input(Vec(loopCount, UInt(log2Ceil(loopCount).W)))
    val condCode = Input(UInt(4.W))
    val outOffset = Input(UInt(1.W))
    val outStatement = Output(UInt(1.W))
    val selectionValid = Output(Bool())
  })

  def selector(slot: Int): UInt = if (slot < loopCount) io.conditionedIndices(slot) else 0.U
  def value(slot: Int): UInt = io.loopIndices(selector(slot))
  def bound(slot: Int): UInt = io.loopBounds(selector(slot))
  def edge(slot: Int): Bool = value(slot) === 0.U || value(slot) === bound(slot) - 1.U

  val x = value(0)
  val y = value(1)
  val h = value(0) +& value(1)
  val w = value(2) +& value(3)
  val padding = h === 0.U || w === 0.U || (h - 1.U) >= bound(0) || (w - 1.U) >= bound(2)
  val group = WireDefault(0.U(bitwidth.W))
  switch(io.condCode) {
    is(1.U) { group := x(0) }                         // ISEVEN: even selects bank zero
    is(2.U) { group := x }                            // SWITCH: index selects the group
    is(3.U) { group := !(x < y) }                     // LT
    is(4.U) { group := !(x > y) }                     // GT
    is(5.U) { group := !(x <= y) }                    // LTE
    is(6.U) { group := !(x >= y) }                    // GTE
    is(7.U) { group := !edge(0) }                     // EDGE
    is(8.U) { group := !(edge(0) || edge(1)) }         // EDGE2OR
    is(9.U) { group := !(edge(0) && edge(1)) }         // EDGE2AND
    is(10.U) { group := !padding }                    // PAD: padding selects bank zero
  }
  val selected = (group * io.outStatementsPerCond) +& io.outOffset
  val neededIndices = Mux(io.condCode === 0.U, 0.U,
    Mux(io.condCode === 10.U, 4.U,
      Mux(io.condCode === 1.U || io.condCode === 2.U || io.condCode === 7.U, 1.U, 2.U)))
  val indicesValid = (0 until loopCount).map(i =>
    i.U >= neededIndices || io.conditionedIndices(i) < loopCount.U).reduce(_ && _)
  io.outStatement := selected(0)
  io.selectionValid := io.condCode <= 10.U && neededIndices <= loopCount.U && indicesValid &&
    selected < bankCount.U && selected < io.usedOutStatements && io.outOffset < io.outStatementsPerCond
}
