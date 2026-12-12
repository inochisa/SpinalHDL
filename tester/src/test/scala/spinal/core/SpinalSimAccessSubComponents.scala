package spinal.core

import sim._
import spinal.sim._

import spinal.tester.{SpinalAnyFunSuite, SpinalSimTester}
import java.util.concurrent.{CyclicBarrier, TimeUnit}
import scala.concurrent.{Await, Future, blocking}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._

object SpinalSimAccessSubComponents {
  class SubSub extends Component {
    val io = new Bundle {
      val a,b = in UInt(8 bits)
      val result = out UInt(8 bits)
    }

    io.result := io.a ^ io.b
    val miaou = (io.a & io.b)

    val miaouVec = Vec(UInt(8 bits), 4)
    miaouVec := Vec(io.a,io.b,io.result,miaou)
  }

  class Sub extends Component {
    val io = new Bundle {
      val a,b = in UInt(8 bits)
      val result = out UInt(8 bits)
    }
    val subSubInst = new SubSub
    subSubInst.io.a <> io.a
    subSubInst.io.b <> io.b
    subSubInst.io.result <> io.result
  }

  class Dut extends Component {
    val io = new Bundle {
      val a,b = in UInt(8 bits)
      val result = out UInt(8 bits)
    }

    val subInst = new Sub
    subInst.io.a <> io.a
    subInst.io.b <> io.b
    subInst.io.result <> io.result
  }

}

class SpinalSimAccessSubComponents extends SpinalAnyFunSuite {
  test("verilator_public signals in independent instances of an exported design") {
    class WideDut extends Component {
      val write = in Bool()
      val data = in Bits(65 bits)
      val address = in UInt(2 bits)
      val value = RegNextWhen(data, write).setName("wide__value").addTag(Verilator.public)
      val mem = Mem(Bits(65 bits), 4).addTag(Verilator.public)
      mem.write(address, data, write)
      val valueOut, memOut = out Bits(65 bits)
      valueOut := value
      memOut := mem.readAsync(address)
    }

    val report = SpinalConfig(targetDirectory = "simWorkspace/public-export").generateVerilog(new WideDut)
    val compiled = SimConfig.withVerilator.withCoverage.compile(report)
    val barrier = new CyclicBarrier(2)
    val runs = (0 until 2).map { index =>
      Future(blocking {
        compiled.doSim(s"instance_$index") { dut =>
          val value = (BigInt(1) << 64) + index
          dut.clockDomain.fallingEdge()
          dut.write #= false
          dut.address #= 2
          sleep(1)
          dut.value #= value
          dut.mem.setBigInt(2, value + 7)
          sleep(1)
          barrier.await(30, TimeUnit.SECONDS)
          assert(dut.value.toBigInt == value)
          assert(dut.mem.getBigInt(2) == value + 7)
          dut.clockDomain.risingEdge()
          sleep(1)
          assert(dut.valueOut.toBigInt == value)
          assert(dut.memOut.toBigInt == value + 7)
        }
      })
    }
    Await.result(Future.sequence(runs), 1.minute)
  }

  SpinalSimTester { env =>
    import env._

    var compiled: SimCompiled[SpinalSimAccessSubComponents.Dut] = null
    test(prefix + "compile") {
      compiled = SimConfig.compile {
        val dut = new SpinalSimAccessSubComponents.Dut
        dut.subInst.subSubInst.miaouVec.simPublic()
        dut.subInst.subSubInst.io.a.simPublic()
        dut.subInst.subSubInst.miaou.simPublic()
        dut.subInst.subSubInst.miaou.pull()
        dut.subInst.subSubInst.io.pull()
        dut.subInst.subSubInst.miaouVec.pull()
        dut.subInst.subSubInst.miaouVec.pull()
        dut.subInst.subSubInst.miaouVec.pull()
        dut.subInst.subSubInst.miaouVec.pull()
        dut
      }
    }

    test(prefix + "simulate") {
      compiled.doSim { dut =>
        for (repeat <- 0 until 1000) {
          dut.io.a.randomize()
          dut.io.b.randomize()
          sleep(1)
          assert(dut.io.result.toInt == (dut.io.a.toInt ^ dut.io.b.toInt))
          assert(dut.subInst.subSubInst.miaou.toInt == (dut.io.a.toInt & dut.io.b.toInt))
          assert(dut.subInst.subSubInst.io.a.toInt == (dut.io.a.toInt))
          assert(dut.subInst.subSubInst.miaouVec(0).toInt == (dut.io.a.toInt))
          assert(dut.subInst.subSubInst.miaouVec(1).toInt == (dut.io.b.toInt))
          assert(dut.subInst.subSubInst.miaouVec(2).toInt == (dut.io.a.toInt ^ dut.io.b.toInt))
          assert(dut.subInst.subSubInst.miaouVec(3).toInt == (dut.io.a.toInt & dut.io.b.toInt))
        }
      }
    }
  }
}
