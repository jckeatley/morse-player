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

object Messages:
  def version(pkgVersion: String): String =
    MessageFormat.format("morse-player v.{0}", pkgVersion)

  def quizInfo(rate: Double, charRate: Double): String =
    MessageFormat.format("Word rate: {0} wpm, Character rate: {1} wpm", rate, charRate)

  def correct(): String =
    MessageFormat.format("Correct!")

  def wrong(word: String): String =
    MessageFormat.format("Wrong! -- {0}", word)

  def score(score: Int, total: Int): String =
    MessageFormat.format("Score: {0}/{1}", score, total)

  def fuzzyClose(diff: Double): String =
    MessageFormat.format("Close... ({0})", diff)

  def fuzzyWrong(diff: Double): String =
    MessageFormat.format("Wrong... ({0})", diff)

  def fuzzyScore(score: Double, total: Int): String =
    MessageFormat.format("Score: {0}/{1}", score, total)
