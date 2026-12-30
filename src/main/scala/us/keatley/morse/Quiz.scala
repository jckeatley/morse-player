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

package us.keatley.morse

import scala.concurrent.Await
import scala.concurrent.duration.Duration
import java.text.DecimalFormat
import java.util.Locale

import org.jline.reader.{EndOfFileException, LineReader, UserInterruptException}
import us.keatley.utility.StringCompareUtility
import us.keatley.messages.Messages

abstract class Quiz(morsePlayer: MorsePlayer, consoleReader: LineReader, wordList: Seq[String]):
  def runQuiz(): Unit =
    if (wordList.isEmpty)
      return
    val statusColumn = wordList.map(_.length).max + 16

    for
      (word, n) <- wordList.zipWithIndex
    do
      Await.ready(morsePlayer.playString(word), Duration.Inf)
      val indexFmt = String.format("%3d", n + 1)
      val prompt = s"$indexFmt: "
      val input =
        try
          consoleReader.readLine(prompt).trim().toUpperCase(Locale.ROOT)
        catch
          case _: UserInterruptException =>
            println()
            sys.exit(130)
          case _: EndOfFileException =>
            println()
            sys.exit(0)
      consoleReader.getTerminal.writer.write(s"\u001b[A\u001b[${statusColumn}G   \u001b[K")
      scoreWord(word, input)
      consoleReader.getTerminal.writer.println()
      consoleReader.getTerminal.flush()
    end for

    printScore()

  def scoreWord(word: String, guessedWord: String): Unit

  def printScore(): Unit

class StandardQuiz(morsePlayer: MorsePlayer, consoleReader: LineReader, wordList: Seq[String])
  extends Quiz(morsePlayer, consoleReader, wordList):
  private var score: Int = 0

  override def scoreWord(word: String, guessedWord: String): Unit =
    if (guessedWord.compareToIgnoreCase(word) == 0)
      consoleReader.getTerminal.writer.write(s"${Console.GREEN}${Messages.correct()}${Console.RESET}")
      score += 1
    else
      consoleReader.getTerminal.writer.write(s"${Console.RED}${Messages.wrong(word)}${Console.RESET}")

  override def printScore(): Unit =
    println(Messages.score(score, wordList.length))

class FuzzyQuiz(morsePlayer: MorsePlayer, consoleReader: LineReader, wordList: Seq[String])
  extends Quiz(morsePlayer, consoleReader, wordList):
  private val decFmt = new DecimalFormat("0.000")
  private var fuzzyScore: Double = 0.0

  override def scoreWord(word: String, guessedWord: String): Unit =
    val diff = StringCompareUtility.stringCompareFuzzy(word, guessedWord)
    if (diff == 1.0)
      consoleReader.getTerminal.writer.write(s"${Console.GREEN}${Messages.correct()}${Console.RESET}")
    else if (diff >= 0.75 && diff < 1.0)
      consoleReader.getTerminal.writer.write(s"${Console.YELLOW}${Messages.fuzzyClose(diff)}${Console.RESET} -- $word")
    else
      consoleReader.getTerminal.writer.write(s"${Console.RED}${Messages.fuzzyWrong(diff)}${Console.RESET} -- $word")
    fuzzyScore += diff

  override def printScore(): Unit =
    println(Messages.fuzzyScore(fuzzyScore, wordList.length))
