package se.brfparlan.emailassist.execution

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.Files

import scala.jdk.CollectionConverters.*

final class TerminalConsole extends ReviewConsole:

  def println(line: String): Unit = Console.out.println(line)

  def readLine(prompt: String): Option[String] =
    Console.out.print(prompt)
    Console.out.flush()
    Option(scala.io.StdIn.readLine())

  def editText(initial: String): Either[String, String] =
    val editor = sys.env.get("VISUAL").orElse(sys.env.get("EDITOR")).map(_.trim).filter(_.nonEmpty).getOrElse("nano")
    val tmp = Files.createTempFile("brf-edit-", ".txt")
    try
      Files.writeString(tmp, initial, StandardCharsets.UTF_8)
      val command = (editor.split("\\s+").toList :+ tmp.toString).asJava
      val exit = ProcessBuilder(command).inheritIO().start().waitFor()
      if exit != 0 then Left(s"editor '$editor' exited with code $exit")
      else Right(Files.readString(tmp, StandardCharsets.UTF_8))
    catch case e: IOException => Left(s"could not run editor '$editor': ${e.getMessage}")
    finally Files.deleteIfExists(tmp)
