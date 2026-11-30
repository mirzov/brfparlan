package se.brfparlan.emailassist.execution

import java.io.IOException
import java.nio.channels.{FileChannel, FileLock, OverlappingFileLockException}
import java.nio.file.{Files, Path, Paths, StandardOpenOption}

/** Held for the whole run: the knowledge base lives in memory, so only one loop may run at a time. */
final class RunLock private (channel: FileChannel, lock: FileLock) extends AutoCloseable:
  def close(): Unit =
    try lock.release()
    finally channel.close()

object RunLock:
  val DefaultFile: Path = Paths.get(".brf", "run.lock")

  def acquire(file: Path = DefaultFile): Either[String, RunLock] =
    try
      Files.createDirectories(file.toAbsolutePath.getParent)
      val channel = FileChannel.open(file, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      val lock =
        try Option(channel.tryLock())
        catch case _: OverlappingFileLockException => None
      lock match
        case Some(l) => Right(RunLock(channel, l))
        case None =>
          channel.close()
          Left(s"another run is already active ($file is locked); only one may run at a time")
    catch case e: IOException => Left(s"failed to lock $file: ${e.getMessage}")
