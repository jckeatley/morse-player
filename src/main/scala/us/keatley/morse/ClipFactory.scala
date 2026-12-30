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

package us.keatley.morse

import java.io.{ByteArrayOutputStream, DataOutputStream}
import java.util.Locale
import javax.sound.sampled.{AudioFormat, AudioSystem, Clip, Mixer}

import us.keatley.messages.Messages
import us.keatley.signal.*

enum Element:
  case DIT, DAH, SP, FSP

/**
 * Creates a ClipFactory.
 * @param amplitude The amplitude of the waveform.
 * @param frequency The frequency (in Hertz)
 * @param charRate The rate of each individual character (words/minute)
 * @param rate The overall rate of text (words/minute)
 * @param attackTime The attack time of a pulse (seconds)
 * @param decayTime The decay time of a pulse (seconds)
 * @param sampleRate The sample rate (samples/second)
 * @param mixer The optional mixer
 * @author jkeatley
 */
class ClipFactory(amplitude: Double, frequency: Double, charRate: Double, rate: Double, attackTime: Time,
                  decayTime: Time, sampleRate: Double, mixer: Option[Mixer.Info] = None):
  import Element.*

  private val ditLength: Double = 1.2/charRate
  private val fditLength: Double = (60.0*charRate - 37.2*rate)/(19.0*charRate*rate)

  private val morseMap: Map[Char, List[Element]] = Map(
    '.' -> List(DIT, SP, DAH, SP, DIT, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),           // . _ . _ . _
    ',' -> List(DAH, SP, DAH, SP, DIT, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),           // _ _ . . _ _
    '?' -> List(DIT, SP, DIT, SP, DAH, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),           // . . _ _ . .
    '\'' -> List(DIT, SP, DAH, SP, DAH, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),          // . _ _ _ _ .
    '!' -> List(DAH, SP, DIT, SP, DAH, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),           // _ . _ . _ _
    '/' -> List(DAH, SP, DIT, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                    // _ . . _ .
    '(' -> List(DAH, SP, DIT, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                    // _ . _ _ .
    ')' -> List(DAH, SP, DIT, SP, DAH, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),           // _ . _ _ . _
    '&' -> List(DIT, SP, DAH, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // . _ . . .
    ':' -> List(DAH, SP, DAH, SP, DAH, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),           // _ _ _ . . .
    ';' -> List(DAH, SP, DIT, SP, DAH, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),           // _ . _ . _ .
    '=' -> List(DAH, SP, DIT, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                    // _ . . . _
    '+' -> List(DIT, SP, DAH, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                    // . _ . _ .
    '-' -> List(DAH, SP, DIT, SP, DIT, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),           // _ . . . . _
    '_' -> List(DIT, SP, DIT, SP, DAH, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),           // . . _ _ . _
    '\"' -> List(DIT, SP, DAH, SP, DIT, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),          // . _ . . _ .
    '$' -> List(DIT, SP, DIT, SP, DIT, SP, DAH, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),  // . . . _ . . _
    '@' -> List(DIT, SP, DAH, SP, DAH, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),           // . _ _ . _ .
    ' ' -> List(FSP, FSP, FSP, FSP),                                                        //
    '\n' -> List(FSP, FSP, FSP, FSP),                                                       //
    'A' -> List(DIT, SP, DAH, FSP, FSP, FSP),                                               // . _
    'B' -> List(DAH, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // _ . . .
    'C' -> List(DAH, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // _ . _ .
    'D' -> List(DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                                      // _ . .
    'E' -> List(DIT, FSP, FSP, FSP),                                                        // .
    'F' -> List(DIT, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // . . _ .
    'G' -> List(DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                                      // _ _ .
    'H' -> List(DIT, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // . . . .
    'I' -> List(DIT, SP, DIT, FSP, FSP, FSP),                                               // . .
    'J' -> List(DIT, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // . _ _ _
    'K' -> List(DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),                                      // _ . _
    'L' -> List(DIT, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // . _ . .
    'M' -> List(DAH, SP, DAH, FSP, FSP, FSP),                                               // _ _
    'N' -> List(DAH, SP, DIT, FSP, FSP, FSP),                                               // _ .
    'O' -> List(DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                                      // _ _ _
    'P' -> List(DIT, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // . _ _ .
    'Q' -> List(DAH, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // _ _ . _
    'R' -> List(DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                                      // . _ .
    'S' -> List(DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                                      // . . .
    'T' -> List(DAH, FSP, FSP, FSP),                                                        // _
    'U' -> List(DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                                      // . . _
    'V' -> List(DIT, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // . . . _
    'W' -> List(DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                                      // . _ _
    'X' -> List(DAH, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // _ . . _
    'Y' -> List(DAH, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // _ . _ _
    'Z' -> List(DAH, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // _ _ . .
    '0' -> List(DAH, SP, DAH, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                    // _ _ _ _ _
    '1' -> List(DIT, SP, DAH, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                    // . _ _ _ _
    '2' -> List(DIT, SP, DIT, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                    // . . _ _ _
    '3' -> List(DIT, SP, DIT, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                    // . . . _ _
    '4' -> List(DIT, SP, DIT, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                    // . . . . _
    '5' -> List(DIT, SP, DIT, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // . . . . .
    '6' -> List(DAH, SP, DIT, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // _ . . . .
    '7' -> List(DAH, SP, DAH, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // _ _ . . .
    '8' -> List(DAH, SP, DAH, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // _ _ _ . .
    '9' -> List(DAH, SP, DAH, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                    // _ _ _ _ .
    // Cyrillic (Russian)
    'А' -> List(DIT, SP, DAH, FSP, FSP, FSP),                                               // . _
    'Б' -> List(DAH, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // _ . . .
    'В' -> List(DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                                      // . _ _
    'Г' -> List(DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                                      // _ _ .
    'Д' -> List(DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                                      // _ . .
    'Е' -> List(DIT, FSP, FSP, FSP),                                                        // .
    'Ё' -> List(DIT, FSP, FSP, FSP),                                                        // .
    'Ж' -> List(DIT, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // . . . _
    'З' -> List(DAH, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // _ _ . .
    'И' -> List(DIT, SP, DIT, FSP, FSP, FSP),                                               // . .
    'Й' -> List(DIT, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // . _ _ _
    'К' -> List(DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),                                      // _ . _
    'Л' -> List(DIT, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // . _ . .
    'М' -> List(DAH, SP, DAH, FSP, FSP, FSP),                                               // _ _
    'Н' -> List(DAH, SP, DIT, FSP, FSP, FSP),                                               // _ .
    'О' -> List(DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                                      // _ _ _
    'П' -> List(DIT, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // . _ _ .
    'Р' -> List(DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                                      // . _ .
    'С' -> List(DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                                      // . . .
    'Т' -> List(DAH, FSP, FSP, FSP),                                                        // _
    'У' -> List(DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                                      // . . _
    'Ф' -> List(DIT, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // . . _ .
    'Х' -> List(DIT, SP, DIT, SP, DIT, SP, DIT, FSP, FSP, FSP),                             // . . . .
    'Ц' -> List(DAH, SP, DIT, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // _ . _ .
    'Ч' -> List(DAH, SP, DAH, SP, DAH, SP, DIT, FSP, FSP, FSP),                             // _ _ _ .
    'Ш' -> List(DAH, SP, DAH, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // _ _ _ _
    'Щ' -> List(DAH, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // _ _ . _
    'Ъ' -> List(DAH, SP, DAH, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                    // _ _ . _ _
    'Ы' -> List(DAH, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // _ . _ _
    'Ь' -> List(DAH, SP, DIT, SP, DIT, SP, DAH, FSP, FSP, FSP),                             // _ . . _
    'Э' -> List(DIT, SP, DIT, SP, DAH, SP, DIT, SP, DIT, FSP, FSP, FSP),                    // . . _ . .
    'Ю' -> List(DIT, SP, DIT, SP, DAH, SP, DAH, FSP, FSP, FSP),                             // . . _ _
    'Я' -> List(DIT, SP, DAH, SP, DIT, SP, DAH, FSP, FSP, FSP)                              // . _ . _
  )
  private val timeBase: TimeBase = Signals.timeBase(sampleRate)
  private val sineSeries: Series[Double] = Signals.sine(frequency, timeBase)
  private val quantizerMapper: Mapper[Double, Int] = Signals.quantizerMapper(-1.0D, 1.0D, -32768, 32767)
  private val format: AudioFormat = AudioFormat(AudioFormat.Encoding.PCM_SIGNED, sampleRate.toFloat, 16, 1, 2,
    sampleRate.toFloat, true)

  def createClip(s: String): Clip =
    val upper = s.toUpperCase(Locale.ROOT)
    val unknown = upper.distinct.filter(ch => !morseMap.contains(ch))
    if (unknown.nonEmpty)
      System.err.println(Messages.unknownCharacters(unknown))
    val elements: List[Element] = upper.flatMap(morseMap.get).flatten.toList
    val morseStream: LazyList[Int] = createMorseStream(elements)
    createClipFromIntStream(morseStream)

  /**
   * Generate a clip from the list of samples calculated by the earlier stages.
   * @param values The list of samples.
   * @return The generated clip
   */
  private def createClipFromIntStream(values: LazyList[Int]): Clip =
    val baos: ByteArrayOutputStream = new ByteArrayOutputStream
    val dos: DataOutputStream = new DataOutputStream(baos)
    values.foreach(value => dos.writeShort(value.toShort))
    dos.flush()
    dos.close()
    val buffer: Array[Byte] = baos.toByteArray
    val clip: Clip = mixer.map(AudioSystem.getClip).getOrElse(AudioSystem.getClip)
    clip.open(format, buffer, 0, buffer.length)
    clip

  /**
   * Creates a list of quantized signal values, given a list of Morse elements
   * (dit, dah, etc.).  Takes the sine signal and multiplies it by an appropriate
   * pulse train to generate the pulses of the morse signal.  Quantizes the result
   * to discrete integer values in the output range.
   * @param elems The list of morse elements to generate a signal for.
   * @return The series of signal values.
   */
  private def createMorseStream(elems: List[Element]): Series[Int] =
    val ampStream: Series[Double] = Signals.constant(amplitude)
    val analogStream: Series[Double] = Signals.multiplier(sineSeries, Signals.multiplier(
      Signals.pulseTrain(attackTime, decayTime, elemsToTiming(elems), timeBase), ampStream))
    quantizerMapper(analogStream)

  /**
   * Takes a series of Morse elements and generates a series of 3-tuples, consisting of a boolean
   * which is {@code true} if the tone is on, the start time of the tone, and the end time of
   * the tone.  It uses the calculated values of ditLength and fditLength.
   * @param elems The list of input elements.
   * @param start The start time of the stream.
   * @return The list of 3-tuples representing the pulse train.
   */
  private def elemsToTiming(elems: List[Element], start: Double = 0.0): LazyList[(Boolean, Time, Time)] =
    elems match
      case DIT :: rest =>
        (true, start, start + ditLength) #:: elemsToTiming(rest, start + ditLength)
      case DAH :: rest =>
        (true, start, start + 3.0 * ditLength) #:: elemsToTiming(rest, start + 3.0 * ditLength)
      case SP :: rest =>
        (false, start, start + ditLength) #:: elemsToTiming(rest, start + ditLength)
      case FSP :: rest =>
        (false, start, start + fditLength) #:: elemsToTiming(rest, start + fditLength)
      case _ =>
        LazyList()
    end match

end ClipFactory
