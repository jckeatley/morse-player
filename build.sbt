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

enablePlugins(JavaAppPackaging)

val jvmVersion = "17"

Compile / scalacOptions ++= Seq("-java-output-version", jvmVersion)
Compile / javacOptions ++= Seq("--release", jvmVersion, "-target", jvmVersion)

lazy val morsePlayer = (project in file("."))
  .settings(
    name := "morse-player",
    maintainer := "jckeatley@gmail.com",
    organization := "us.keatley.morse",
    version := "1.0.7",
    scalaVersion := "3.9.0",
    libraryDependencies ++= Seq(
      "org.jline" % "jline" % "4.7.1",
      "org.scalatest" %% "scalatest" % "3.2.20" % "test"
    ),
    resolvers ++= Seq(
      Resolver.DefaultMavenRepository,
      Resolver.typesafeRepo("releases")
    ),
    Compile / resourceGenerators += Def.task {
      val file = (Compile / resourceManaged).value / "us" / "keatley" / "morse" / "version.txt"
      IO.write(file, version.value)
      Seq(file)
    }.taskValue
  )
