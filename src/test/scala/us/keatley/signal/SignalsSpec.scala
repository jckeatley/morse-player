/*
 * Copyright (C) 2026 Jonathan Keatley
 * This program is free software: you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation, version 3.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT ANY
 * WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
 * PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program. If not, see <https://www.gnu.org/licenses/>.
 */

package us.keatley.signal

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SignalsSpec extends AnyFlatSpec with Matchers:
  "Signals" should "return a constant series" in:
    val constant = Signals.constant(2.0)
    assert(constant.take(10).toList == List.fill(10)(2.0))

  it should "return a sine series" in:
    val sine = Signals.sine(1.0, Signals.timeBase(16.0))
    val bias = Signals.constant(-1.0)
    val sum = Signals.adder(sine, bias)
    val quantMapper = Signals.quantizerMapper(-2.0, 0.0, 0, 1023)
    assert(quantMapper(sum).take(16).toList.map(_.abs) == List(511, 707, 873, 984, 1023, 984, 873, 707, 511, 315, 149,
      38, 0, 38, 149, 315))

  it should "return a square wave series" in:
    val squareWave = Signals.squareWave(1.0, Signals.timeBase(10.0))
    val quantMapper = Signals.quantizerMapper(0.0, 1.0, 0, 1024)
    assert(quantMapper(squareWave).take(10).toList == List(0, 0, 0, 0, 0, 1024, 1024, 1024, 1024, 1024))

  it should "return a pulse train series" in:
    val toneStartStop = LazyList((true, 0.0, 0.05), (false, 0.05, 0.1), (true, 0.1, 0.15), (false, 0.15, 0.2))
    val pulseTrain = Signals.pulseTrain(0.0, 0.0, toneStartStop, Signals.timeBase(100.0))
    val quantMapper = Signals.quantizerMapper(0.0, 1.0, 0, 8)
    assert(quantMapper(pulseTrain).toList == List(8, 8, 8, 8, 8, 0, 0, 0, 0, 8, 8, 8, 8, 0, 0, 0, 0))

  it should "return a multiplier series" in:
    val multiplier = Signals.multiplier(Signals.constant(2.0), Signals.constant(3.0))
    assert(multiplier.take(5).toList == List(6.0, 6.0, 6.0, 6.0, 6.0))

  it should "return a quantizer" in:
    val quantizer: Quantizer = Signals.quantizer(-1.0, 1.0, -32768, 32767)
    assert(quantizer(-1.0) == -32768)
    assert(quantizer(-0.5) == -16385)
    assert(quantizer(0.0) == -1)
    assert(quantizer(0.5) == 16383)
    assert(quantizer(1.0) == 32767)
