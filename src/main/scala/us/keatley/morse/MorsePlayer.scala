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

import scala.annotation.tailrec
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, Future, Promise}
import scala.io.Source
import java.io.BufferedInputStream
import java.util.{Locale, MissingResourceException}
import java.util.zip.GZIPInputStream
import javax.sound.sampled.*

import org.jline.reader.LineReaderBuilder

import us.keatley.messages.Messages

/**
  * @author jkeatley
  */
object MorsePlayer:
  private val MaxGeneratedWords = 100

  def main(args: Array[String]): Unit =
    val params = parseArgs(args.toList)
    val minLength = params.get("MIN").asInstanceOf[Option[Int]]
    val maxLength = params.get("MAX").asInstanceOf[Option[Int]]
    val words = params.getOrElse("WORDS", Nil).asInstanceOf[List[String]].reverse
      .map(_.toUpperCase(Locale.ROOT))
    val file = params.get("FILE").asInstanceOf[Option[String]]
    val tone = params.getOrElse("TONE", 800.0).asInstanceOf[Double]
    val count = params.getOrElse("COUNT", if (words.nonEmpty) words.length else 10).asInstanceOf[Int]
    val charRate = params.getOrElse("CHARRATE", 18.0).asInstanceOf[Double]
    val rate = params.getOrElse("RATE", 13.0).asInstanceOf[Double]
    val genRandom = params.contains("RANDOM")
    val letters = params.contains("LETTERS")
    val digits = params.contains("DIGITS")
    val punctuation = params.contains("PUNCT")
    val quiz = params.contains("QUIZ")
    val fuzzy = params.contains("FUZZY")
    val dictFile = params.get("DICTFILE").asInstanceOf[Option[String]]
    val sampleRate = params.getOrElse("SAMPLERATE", 44100.0).asInstanceOf[Double]
    val mixerName = params.get("MIXER").asInstanceOf[Option[String]]
    val aTime = params.getOrElse("ATIME", 0.002).asInstanceOf[Double]
    val dTime = params.getOrElse("DTIME", 0.002).asInstanceOf[Double]
    val verboseFlag = params.contains("VERBOSE")
    val showVersion = params.contains("VERSION")
    if (showVersion)
      println(Messages.version(appVersion))
      return

    val wordList =
      if (file.nonEmpty || words.nonEmpty)
        words
      else
        if (count > MaxGeneratedWords)
          System.err.println(Messages.wordCountLimit(MaxGeneratedWords))
          sys.exit(1)
        if (count < 1)
          System.err.println(Messages.wordCountMinimum())
          sys.exit(1)
        val minBound = minLength.getOrElse(if (genRandom) 2 else 0)
        val maxBound = maxLength.getOrElse(if (genRandom) 8 else Int.MaxValue)
        if (minBound > maxBound)
          System.err.println(Messages.lengthRange())
          sys.exit(1)
        if (genRandom)
          new RandomWordGenerator(maxLength.getOrElse(8), minLength.getOrElse(2), letters, digits, punctuation)
            .genWords(count)
        else
          val source =
            dictFile.map(Source.fromFile).getOrElse {
              val path = "english.dict.gz"
              val classLoader = getClass.getClassLoader
              val is = classLoader.getResourceAsStream(path)
              if (is == null)
                throw new MissingResourceException(s"Cannot load resource: $path", getClass.getName, path)
              Source.fromInputStream(new BufferedInputStream(new GZIPInputStream(is)))
            }
          try
            val dict = new DictWordGenerator(source, maxLength, minLength)
            val available = dict.matchingWordCount
            if (available == 0)
              System.err.println(Messages.noMatchingWords())
              sys.exit(1)
            else if (available < count)
              System.err.println(Messages.notEnoughWords(available, count))
              sys.exit(1)
            dict.genWords(count)
          finally
            source.close()
    val consoleReader = LineReaderBuilder.builder().build()
    val mixerInfos = AudioSystem.getMixerInfo
    val mixerInfo = mixerName.flatMap(nm => mixerInfos.find(p => p.getName == nm))
      .orElse(mixerInfos.find(mi => mi.getName.contains("[default]")))
    val morsePlayer = new MorsePlayer(1.0, tone, if (rate > charRate) rate else charRate, rate, sampleRate, aTime,
      dTime, mixerInfo)

    if (file.nonEmpty)
      val path = file.get
      val (src, closeAfter) =
        if (path == "-") (Source.stdin, false)
        else (Source.fromFile(path), true)
      try
        for
          line <- src.getLines()
        do
          Await.ready(morsePlayer.playString(line.strip() + " "), Duration.Inf)
      finally
        if (closeAfter) src.close()
    else
      if (quiz)
        if (verboseFlag)
          println(Messages.quizInfo(rate, charRate))

        val quiz =
          if (fuzzy)
            FuzzyQuiz(morsePlayer, consoleReader, wordList)
          else
            StandardQuiz(morsePlayer, consoleReader, wordList)
        quiz.runQuiz()
      else
        Await.ready(morsePlayer.playString(wordList.mkString(" ")), Duration.Inf)
      end if
    end if

  @tailrec
  private def parseArgs(args: List[String], accum: Map[String,Any] = Map.empty): Map[String,Any] =
    args match
      case ("-m" | "--minlength") :: rest =>
        val (value, tail) = takeValue("--minlength", rest)
        parseArgs(tail, accum + ("MIN" -> parseIntArg("--minlength", value)))
      case ("-M" | "--maxlength") :: rest =>
        val (value, tail) = takeValue("--maxlength", rest)
        parseArgs(tail, accum + ("MAX" -> parseIntArg("--maxlength", value)))
      case ("-t" | "--tone") :: rest =>
        val (value, tail) = takeValue("--tone", rest)
        parseArgs(tail, accum + ("TONE" -> parseDoubleArg("--tone", value)))
      case ("-C" | "--charrate") :: rest =>
        val (value, tail) = takeValue("--charrate", rest)
        parseArgs(tail, accum + ("CHARRATE" -> parseDoubleArg("--charrate", value)))
      case ("-r" | "--rate") :: rest =>
        val (value, tail) = takeValue("--rate", rest)
        parseArgs(tail, accum + ("RATE" -> parseDoubleArg("--rate", value)))
      case ("-c" | "--count") :: rest =>
        val (value, tail) = takeValue("--count", rest)
        parseArgs(tail, accum + ("COUNT" -> parseIntArg("--count", value)))
      case ("-R" | "--random") :: rest =>
        parseArgs(rest, accum + ("RANDOM" -> true))
      case ("-l" | "--letters") :: rest =>
        parseArgs(rest, accum + ("LETTERS" -> true))
      case ("-D" | "--digits") :: rest =>
        parseArgs(rest, accum + ("DIGITS" -> true))
      case ("-p" | "--punctuation") :: rest =>
        parseArgs(rest, accum + ("PUNCT" -> true))
      case ("-q" | "--quiz") :: rest =>
        parseArgs(rest, accum + ("QUIZ" -> true))
      case ("-d" | "--dictionary") :: rest =>
        val (value, tail) = takeValue("--dictionary", rest)
        parseArgs(tail, accum + ("DICTFILE" -> value))
      case ("-f" | "--file") :: rest =>
        val (value, tail) = takeValue("--file", rest)
        parseArgs(tail, accum + ("FILE" -> value))
      case ("-s" | "--samplerate") :: rest =>
        val (value, tail) = takeValue("--samplerate", rest)
        parseArgs(tail, accum + ("SAMPLERATE" -> parseDoubleArg("--samplerate", value)))
      case "--fuzzy" :: rest =>
        parseArgs(rest, accum + ("FUZZY" -> true))
      case "--mixer" :: rest =>
        val (value, tail) = takeValue("--mixer", rest)
        parseArgs(tail, accum + ("MIXER" -> value))
      case "--attacktime" :: rest =>
        val (value, tail) = takeValue("--attacktime", rest)
        parseArgs(tail, accum + ("ATIME" -> parseDoubleArg("--attacktime", value)))
      case "--decaytime" :: rest =>
        val (value, tail) = takeValue("--decaytime", rest)
        parseArgs(tail, accum + ("DTIME" -> parseDoubleArg("--decaytime", value)))
      case "--verbose" :: rest =>
        parseArgs(rest, accum + ("VERBOSE" -> true))
      case "--version" :: rest =>
        parseArgs(rest, accum + ("VERSION" -> true))
      case "--help" :: rest =>
        usage()
      case flag :: _ if flag.startsWith("-") =>
        System.err.println(Messages.unknownOption(flag))
        sys.exit(1)
      case word :: rest =>
        val words = accum.getOrElse("WORDS", Nil).asInstanceOf[List[String]]
        parseArgs(rest, accum + ("WORDS" -> (word :: words)))
      case Nil => accum
    end match

  private def takeValue(option: String, rest: List[String]): (String, List[String]) =
    rest match
      case value :: tail => (value, tail)
      case Nil =>
        System.err.println(Messages.missingValue(option))
        sys.exit(1)

  private def parseIntArg(option: String, value: String): Int =
    value.toIntOption.getOrElse {
      System.err.println(Messages.invalidNumber(option, value))
      sys.exit(1)
    }

  private def parseDoubleArg(option: String, value: String): Double =
    value.toDoubleOption.getOrElse {
      System.err.println(Messages.invalidNumber(option, value))
      sys.exit(1)
    }

  private def appVersion: String =
    val fromResource =
      Option(getClass.getClassLoader.getResourceAsStream("us/keatley/morse/version.txt")).flatMap { in =>
        try
          Option(Source.fromInputStream(in, "UTF-8").mkString.trim).filter(_.nonEmpty)
        finally
          in.close()
      }
    val fromPackage =
      Option(getClass.getPackage).flatMap(pkg => Option(pkg.getImplementationVersion)).filter(_.nonEmpty)
    fromResource.orElse(fromPackage).getOrElse("unknown")

  private def usage(): Nothing =
    println(Messages.usageText(800, 18, 13, true, false, false, 44100.0, 0.002, 0.002))
    sys.exit(1)

/**
  * Creates a MorsePlayer.
  * @param amplitude The amplitude of the waveform, above and below 0
  * @param frequency The frequency in Hertz
  * @param charRate The rate of each individual character (words/minute)
  * @param rate The overall rate of Morse characters (words/minute)
  * @param sampleRate The sample rate of the digital audio
  * @param attackTime The attack time (seconds)
  * @param decayTime The decay time (seconds)
  * @param mixer The mixer to play the audio through
  */
class MorsePlayer(amplitude: Double, frequency: Double, charRate: Double, rate: Double, sampleRate: Double,
                  attackTime: Double, decayTime: Double, mixer: Option[Mixer.Info] = None):
  private val clipFactory = new ClipFactory(amplitude, frequency, charRate, rate, attackTime, decayTime, sampleRate, mixer)

  /**
   * Plays the string and returns the future for this playback. The future is created before the clip
   * starts, so a STOP delivered during start still completes the future the caller receives.
   */
  def playString(s: String): Future[MorsePlayer] =
    val done = Promise[MorsePlayer]()
    val clip = clipFactory.createClip(s)
    if (clip.getFrameLength <= 0)
      if (clip.isOpen) clip.close()
      done.success(this)
    else
      val listener = new LineListener:
        def update(event: LineEvent): Unit =
          if (event.getType == LineEvent.Type.STOP && done.trySuccess(MorsePlayer.this))
            val line = event.getLine
            line.removeLineListener(this)
            if (line.isOpen)
              line.close()
      clip.addLineListener(listener)
      clip.setFramePosition(0)
      clip.start()
    done.future
