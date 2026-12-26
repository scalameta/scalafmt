package org.scalafmt

import java.nio.file.*

import scala.concurrent.*
import scala.io.Codec

object TestPlatformCompat {
  def executeAndWait(body: => Unit)(timeoutSeconds: Option[Int]): Unit = {
    val future = Future(body)(ExecutionContext.Implicits.global)
    timeoutSeconds
      .foreach(x => Await.ready(future, duration.Duration(x, duration.SECONDS)))
  }

  def appendFile(file: Path, content: String)(implicit codec: Codec): Unit =
    Files.write(file, content.getBytes(codec.charSet), StandardOpenOption.APPEND)
}
