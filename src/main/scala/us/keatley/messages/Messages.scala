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

package us.keatley.messages

import java.text.MessageFormat
import java.util.{Locale, ResourceBundle}

object Messages:
  val bundle: ResourceBundle = ResourceBundle.getBundle("us.keatley.messages.Messages", Locale.getDefault)
  
  def version(pkgVersion: String): String =
    MessageFormat.format(bundle.getString("version"), pkgVersion)

  def quizInfo(rate: Double, charRate: Double): String =
    MessageFormat.format(bundle.getString("word.rate.char.rate"), rate, charRate)

  def correct(): String =
    MessageFormat.format(bundle.getString("correct"))

  def wrong(word: String): String =
    MessageFormat.format(bundle.getString("wrong"), word)

  def score(score: Int, total: Int): String =
    MessageFormat.format(bundle.getString("score"), score, total)

  def fuzzyClose(diff: Double): String =
    MessageFormat.format(bundle.getString("fuzzy.close"), diff)

  def fuzzyWrong(diff: Double): String =
    MessageFormat.format(bundle.getString("fuzzy.wrong"), diff)

  def fuzzyScore(score: Double, total: Int): String =
    MessageFormat.format(bundle.getString("fuzzy.score"), score, total)

  def wordCountLimit(limit: Int): String =
    MessageFormat.format(bundle.getString("word.count.limit"), limit)

  def wordCountMinimum(): String =
    MessageFormat.format(bundle.getString("word.count.minimum"))

  def lengthRange(): String =
    MessageFormat.format(bundle.getString("length.range"))

  def invalidNumber(option: String, value: String): String =
    MessageFormat.format(bundle.getString("invalid.number"), option, value)

  def missingValue(option: String): String =
    MessageFormat.format(bundle.getString("missing.value"), option)

  def unknownOption(option: String): String =
    MessageFormat.format(bundle.getString("unknown.option"), option)

  def unknownCharacters(characters: String): String =
    MessageFormat.format(bundle.getString("unknown.characters"), characters)

  def noMatchingWords(): String =
    MessageFormat.format(bundle.getString("dictionary.no.match"))

  def notEnoughWords(available: Int, requested: Int): String =
    MessageFormat.format(bundle.getString("dictionary.not.enough"), available, requested)
    
  def usageText(toneFreq: Int, charRate: Int, rate: Int, useLetters: Boolean, useDigits: Boolean, usePunct: Boolean,
                sampleRate: Double, attackTime: Double, decayTime: Double): String =
    MessageFormat.format(bundle.getString("usageText"), toneFreq, charRate, rate, useLetters, useDigits, usePunct,
      sampleRate, attackTime, decayTime)
