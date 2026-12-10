package us.keatley.signal

import org.scalatest.flatspec.AnyFlatSpec

class SignalsSpec extends AnyFlatSpec {
  "Signals" should "return a constant series" in {
    val constant = Signals.constant(1.0)
    assert(constant.take(10).toList == List.fill(10)(1.0))
  }

  "Signals" should "return a sine series" in {
    val sine = Signals.sine(1.0, Signals.timeBase(1.0))
    assert(sine.take(10).toList.map(_.abs) == List(1.0, 0.8414709848078965, 0.9092974268256817, 0.1411200080598672, -0.7568024953079282, -0.9589242746631385, -0.2794154981989209, 0.6570614035087711, 0.9899924966004454, 0.4161468365471424))
  }

  "Signals" should "return a square wave series" in {
    val squareWave = Signals.squareWave(1.0, Signals.timeBase(1.0))
    assert(squareWave.take(10).toList == List(1.0, -1.0, 1.0, -1.0, 1.0, -1.0, 1.0, -1.0, 1.0, -1.0))
  }

  "Signals" should "return a pulse train series" in {
    val pulseTrain = Signals.pulseTrain(1.0, 0.1, Signals.timeBase(1.0))
    assert(pulseTrain.take(10).toList == List(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0))
  }

  "Signals" should "return a multiplier series" in {
    val multiplier = Signals.multiplier(Signals.constant(1.0), Signals.constant(2.0))
    assert(multiplier.take(10).toList == List(1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0))
  }

  "Signals" should "return a quantizer mapper" in {
    val quantizer = Signals.quantizerMapper(-1.0, 1.0, -32768 to 32767)
    assert(quantizer(-1.0) == -32768)
    assert(quantizer(0.0) == 0)
    assert(quantizer(1.0) == 32767)
  }
}
