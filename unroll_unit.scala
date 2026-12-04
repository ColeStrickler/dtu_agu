package agu

import chisel3._
import chisel3.util._
//import firrtl.options.TargetDirAnnotation
//import midas.targetutils.SynthesizePrintf


case class UnrolledInitBundle(params: AGUParams2, maxOffsetBitWidth: Int) extends Bundle
{
    val OutStmtStart = Output(Bool())
    val RegInitValues = Output(Vec(params.nLoopRegs, UInt(maxOffsetBitWidth.W)))
}


case class UnrollUnitIO(params: AGUParams2, maxOffsetBitWidth: Int) extends Bundle
{
    val AddressIn = Flipped(Decoupled(UInt(maxOffsetBitWidth.W))) 
    val nForLoopsActive = Input(UInt(log2Ceil(params.nLoopRegs).W))
    val MagicNumbers = Input(Vec(params.nLoopRegs, MagicNumber(params.bitwidth)))
    val DataSize = Input(UInt(8.W))
    val TwoStatements = Input(Bool())
    val rstGlobal = Input(Bool())

    val UnrolledInit = Decoupled(new UnrolledInitBundle(params, maxOffsetBitWidth))
    
}


class UnrollUnit(params: AGUParams2, maxOffsetBitWidth: Int) extends Module
{
    val io = IO(new UnrollUnitIO(params, maxOffsetBitWidth))
    val shift_divider = Module(new ShiftDivider(maxOffsetBitWidth))

    /*
        We need to mark wehen we can reasonably take input IO
    */
    
    val actively_computing = RegInit(false.B)
    //val debug_addr_reg = RegInit(0.U(32.W))
    //val debug_div_reg = RegInit(0.U(32.W))
    actively_computing := Mux(actively_computing, !io.UnrolledInit.fire, io.AddressIn.fire)
    io.AddressIn.ready := !actively_computing

   // debug_addr_reg := Mux(io.AddressIn.fire, io.AddressIn.bits, debug_addr_reg)
   


    shift_divider.io.addr_in := io.AddressIn.bits
    shift_divider.io.data_size.valid := io.AddressIn.fire // make sure we set up datasize first
    shift_divider.io.data_size.bits := io.DataSize
    val access_num = shift_divider.io.quotient
   // debug_div_reg := Mux(io.AddressIn.fire, access_num, debug_div_reg)

    val i_Reg = RegInit(false.B)
    val i_RegValue = RegInit(0.U(maxOffsetBitWidth.W))
    i_Reg := io.AddressIn.fire
    i_RegValue := Mux(io.AddressIn.fire, access_num, i_RegValue)

    val entry = params.nLoopRegs.U - io.nForLoopsActive
    when(io.AddressIn.fire)
    {

     //  SynthesizePrintf("[UnrollUnit] io.AddressIn.fire 0x%x loopsUsed %d, data size %d, ENTRY: %d\n", io.AddressIn.bits, io.nForLoopsActive, io.DataSize, entry)
        /*
            This shouldn't happen since we are asserting only power of 2
        */
        //SynthesizePrintf("shift_divider.io.remainder === 0.U %d, remainder: %d\n", shift_divider.io.remainder === 0.U, shift_divider.io.remainder)
    }



    /*
        These units are pipelined, and each perform a step of the unroll algorithm
        using the magic numbers
    */
    val UnrollSegments = VecInit(
        (0 until params.nLoopRegs - 1).map { unitIdx =>
            val unroll_seg = Module(new UnrollSegment32(unitIdx, maxOffsetBitWidth)) 
            val uio = unroll_seg.io
            uio
        }
    )
    UnrollSegments.foreach{u => u.rstGlobal := io.rstGlobal}



    val IndicesValidOut = Wire(Vec(params.nLoopRegs, Bool()))
    val AllIndicesValid = IndicesValidOut.reduce(_ && _)
    /*
        Here we attach the first and last UnrollSegments to their correct inputs/outputs

        The first one (index 0) is only used when all loop registers are used, and can only get input from ShiftDivider
    */
    val last = (params.nLoopRegs - 1)
    val singleLoop = (io.nForLoopsActive === 1.U)
    // The final stride is one or two, so quotient/remainder need only a shift/bit.
    val innerInput = Mux(singleLoop, i_RegValue, UnrollSegments(last - 1).remainder)
    val innerInputValid = Mux(singleLoop, i_Reg, UnrollSegments(last - 1).index.valid)
    val innerIndex = Reg(UInt(maxOffsetBitWidth.W))
    val innerValid = RegInit(false.B)
    val innerStatement = RegInit(false.B)
    when (innerInputValid && !innerValid) {
        innerIndex := Mux(io.TwoStatements, innerInput >> 1, innerInput)
        innerStatement := io.TwoStatements && innerInput(0)
        innerValid := true.B
    }
    when (io.UnrolledInit.fire || io.rstGlobal) { innerValid := false.B }
    io.UnrolledInit.bits.RegInitValues(last) := innerIndex
    io.UnrolledInit.bits.OutStmtStart := innerStatement
    IndicesValidOut(last) := innerValid

    val allLoopsUsed = (io.nForLoopsActive === params.nLoopRegs.U)
    io.UnrolledInit.bits.RegInitValues(0) := UnrollSegments(0).index.bits
    UnrollSegments(0).inValue.bits := i_RegValue
    UnrollSegments(0).inValue.valid := i_Reg && allLoopsUsed // only valid when using all loop regs
    UnrollSegments(0).magic := io.MagicNumbers(0)
    UnrollSegments(0).rst := io.UnrolledInit.fire
    IndicesValidOut(0) := Mux(allLoopsUsed, UnrollSegments(0).index.valid, true.B)
    

    
    /* 
        Until or to zero? are we handling the zero index correctly

    */


    for (i <- (params.nLoopRegs-2) until 0 by -1)
    {
        // indicates unused
        val isInactive = params.nLoopRegs.U-i.U >= io.nForLoopsActive

        /*
            where we start the pipeline, this will create dynamic pipeline latency
        */
        when (i.U === entry)
        {
            // we use access num as we need the ShiftDivide preprocessing step done first
            UnrollSegments(i).inValue.bits := i_RegValue
            UnrollSegments(i).inValue.valid := i_Reg
            when(io.AddressIn.valid)
            {
               //  SynthesizePrintf("UnrollUnit io.addressin.valid Here\n")
            }
           
        }
        .otherwise
        {
            UnrollSegments(i).inValue.bits := UnrollSegments(i-1).remainder
            // currently these valids stay on, may want to shut off after 1 cycle high
            UnrollSegments(i).inValue.valid := UnrollSegments(i-1).index.valid
        }


        /* 
            Pass in magic numbers
        */
        UnrollSegments(i).magic := io.MagicNumbers(i)


        /* 
            We reset when fully unrolled 
        */
        UnrollSegments(i).rst := io.UnrolledInit.fire

        /*
            We need to decide whether we want to hold these values in registers or 
            pass out one at a time.

            I think we should hold the values and then push out all at once
            UPDATE: this actually may be a bad idea, as this will prevent true pipelining?
                    Need to think about this more deeply

                    but also may not be an issue, as we will already be dealing with downstream
                    latency blocking from filled fetch units and memory request round trip

                    either way I should come up with a non-blocking pipeline design
        */
        io.UnrolledInit.bits.RegInitValues(i) := UnrollSegments(i).index.bits


        /* 
            We just set inactives to true
        */
        IndicesValidOut(i) := Mux(isInactive, true.B, UnrollSegments(i).index.valid)

    }

    when (AllIndicesValid)
    {
       // SynthesizePrintf("WorkingAddr 0x%x, Working access_num %d\n", debug_addr_reg, debug_div_reg)
        for (i <- 0 until IndicesValidOut.size)
        {       
           // SynthesizePrintf("IndicesValidOut(%d): %d\n", i.U, IndicesValidOut(i))
           // SynthesizePrintf("UnrollSegments(%d).index.bits %d\n", i.U, UnrollSegments(i).index.bits)
        }
    }

    io.UnrolledInit.valid := AllIndicesValid

}
