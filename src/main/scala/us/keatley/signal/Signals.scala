/*
 * Copyright (C) 2025 Jonathan Keatley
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

import scala.math.*

type Time = Double

type TimeFunction = Time => Double

/**
  * A trait representing a source of data.
  */
trait Source[T]:
  /**
    * Gets the next sample from the Source.
    *
    * @return The next sample
    */
  def apply(): Series[T]

type Series[T] = LazyList[T]

/**
  * An interface for any object that generates a stream of constant values.
  *
  * @param level The constant value to generate
  */
class Constant(level: Double) extends Source[Double]:
  override def apply(): Series[Double] = level #:: apply()

/**
  * A time base generator, generating time in seconds.
  *
  * @param rate The rate at which the timebase advances, in ticks/second.
  */
class TimeBase(rate: Double) extends Source[Time]:
  override def apply(): Series[Time] = currentTick(0L).map(_ / rate)

  private def currentTick(tick: Long): Series[Long] = tick #:: currentTick(tick + 1L)

class TimeSeries(function: TimeFunction) extends (TimeBase => Series[Double]):
  def apply(timeBase: TimeBase): Series[Double] = timeBase().map(function)

class Mapper[T, U](op: T => U) extends (Series[T] => Series[U]):
  override def apply(input: Series[T]): Series[U] = input map { v => op(v) }

/**
  * A function that takes two streams and combines them, using an operator specified
  * to operate on the two streams to produce a single output stream.
  *
  * @param op The operator that operates on two values, producing a single value
  * @tparam T The type of the incoming and output stream
  */
class Combiner[T](op: (T, T) => T) extends ((Series[T], Series[T]) => Series[T]):
  override def apply(input1: Series[T], input2: Series[T]): Series[T] = input1.zip(input2) map { (v1, v2) =>
    op(v1, v2)
  }

/**
  * A combiner that multiplies the two incoming streams.
  */
object Multiplier extends Combiner[Double](_ * _)

/**
  * A combiner that adds the two incoming streams.
  */
object Adder extends Combiner[Double](_ + _)

/**
  * A sine wave generator.
  *
  * @param frequency The frequency of the sine function (Hz).
  */
class SineFunction(frequency: Double) extends TimeFunction:
  override def apply(input: Time): Double = sin(2.0D * Pi * frequency * input)

/**
  * A square wave generator. Generates square waves with minimum value 0.0 and maximum value 1.0.
  *
  * @param frequency The frequency of the square waves (Hz).
  */
class SquareWaveFunction(frequency: Double) extends TimeFunction:
  override def apply(time: Time): Double =
    val output = frequency * time
    floor(2.0D * (output - floor(output)))

/**
  * A duration gate, which truncates the incoming stream after the timebase reaches the duration.
  *
  * @param timeBase The timebase to use for timing
  * @param duration the length of time to pass the incoming stream
  */
class DurationGate(timeBase: TimeBase, duration: Double) extends (Series[Double] => Series[Double]):
  override def apply(input: Series[Double]): Series[Double] = gatedStream(input.zip(timeBase()))

  private def gatedStream(inputAndTime: Series[(Double, Double)]): Series[Double] =
    inputAndTime match
      case (value, time) #:: rest =>
        if (time <= duration) {
          value #:: gatedStream(rest)
        } else {
          LazyList()
        }
      case LazyList() => LazyList()

/**
  * A pulse function, with pulse length, attack time, and decay time.  Attack and decay are linear changes
  * from 0 to 1 and back again.  Amplitude is 1.0.
  *
  * @param pulseLength The total length of the pulse, including attack and decay
  * @param attackTime  The length of time it takes for the amplitude to increase from 0 to 1
  * @param decayTime   The length of time it takes for the amplitude to decrease from 1 to 0
  * @param startTime   The start time of the pulse.
  */
class PulseFunction(val pulseLength: Time, val attackTime: Time, val decayTime: Time, val startTime: Time = 0.0D)
  extends TimeFunction:
  override def apply(time: Time): Double =
    val lTime = time - startTime
    if (lTime >= 0.0 && lTime < attackTime)
      lTime / attackTime
    else if (lTime >= attackTime && lTime < (pulseLength - decayTime))
      1.0
    else if (lTime >= (pulseLength - decayTime) && lTime < pulseLength)
      (pulseLength - lTime) / decayTime
    else
      0.0

  def isFuture(time: Time): Boolean = time < startTime

  def isInRange(time: Time): Boolean =
    time >= startTime && time < startTime + pulseLength

class PulseTrain(attackTime: Double, decayTime: Double):
  private def pulseTrain(timeStream: Series[Time], tone: Boolean, startTime: Time, endTime: Time,
      toneStartEnd: Series[(Boolean, Double, Double)]): Series[Double] =
    timeStream match
      case time #:: timeStreamRest =>
        val pulseTime = time - startTime
        val pulseEnd = endTime - startTime
        if (pulseTime >= 0 && pulseTime < pulseEnd)
          val value =
            if (tone && pulseTime >= 0.0 && pulseTime < attackTime)
              pulseTime/attackTime
            else if (tone && pulseTime >= attackTime && pulseTime < (pulseEnd - decayTime))
              1.0
            else if (tone && pulseTime >= (pulseEnd - decayTime) && pulseTime < pulseEnd)
              (pulseEnd - pulseTime)/decayTime
            else
              0.0
          value #:: pulseTrain(timeStreamRest, tone, startTime, endTime, toneStartEnd)
        else
          toneStartEnd match
            case (nextTone, nextStart, nextEnd) #:: toneStartEndRest =>
              pulseTrain(timeStreamRest, nextTone, nextStart, nextEnd, toneStartEndRest)
            case LazyList() => LazyList()

  def apply(toneStartEnd: Series[(Boolean, Time, Time)], timeBase: TimeBase): Series[Double] =
    toneStartEnd match
      case (tone, start, end) #:: toneStartEndRest =>
        pulseTrain(timeBase(), tone, start, end, toneStartEndRest)
      case LazyList() => LazyList()

/**
  * A quantizer, which forces the input double stream into a discrete set of values.
  *
  * @param minInput The minimum value accepted.
  * @param maxInput The maximum value accepted.
  * @param minOutput The minimum output value.
  * @param maxOutput The maximum output value.
  */
class Quantizer(minInput: Double, maxInput: Double, minOutput: Int, maxOutput: Int) extends (Double => Int):
  assert(minOutput < maxOutput, "'minOutput' must be less than 'maxOutput'.")

  override def apply(input: Double): Int =
    val out = ((input - minInput) * (maxOutput - minOutput) / (maxInput - minInput)).toInt + minOutput
    if (out < minOutput) {
      minOutput
    } else if (out > maxOutput) {
      maxOutput
    } else {
      out
    }

object Signals:
  def timeBase(rate: Double): TimeBase = new TimeBase(rate)

  /* Time Functions */
  
  def constant(amplitude: Double): Series[Double] = Constant(amplitude)()

  def sine(frequency: Double, timeBase: TimeBase): Series[Double] =
    TimeSeries(SineFunction(frequency))(timeBase)

  def squareWave(frequency: Double, timeBase: TimeBase): Series[Double] =
    TimeSeries(SquareWaveFunction(frequency))(timeBase)
  
  def pulseTrain(attackTime: Double, decayTime: Double, toneStartEnd: Series[(Boolean, Time, Time)],
                 timeBase: TimeBase): Series[Double] =
    PulseTrain(attackTime, decayTime)(toneStartEnd, timeBase)

  def adder(series1: Series[Double], series2: Series[Double]): Series[Double] = Adder(series1, series2)

  def multiplier(series1: Series[Double], series2: Series[Double]): Series[Double] =
    Multiplier(series1, series2)

  def quantizer(inputMin: Double, inputMax: Double, minOutput: Int, maxOutput: Int): Quantizer =
    Quantizer(inputMin, inputMax, minOutput, maxOutput)

  def quantizerMapper(inputMin: Double, inputMax: Double, minOutput: Int, maxOutput: Int): Mapper[Double, Int] =
    Mapper(quantizer(inputMin, inputMax, minOutput, maxOutput))

// vi:set ts=4 sw=4 et:
