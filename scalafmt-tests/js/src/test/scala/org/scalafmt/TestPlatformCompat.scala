package org.scalafmt

import java.nio.file.Path

import scala.annotation.nowarn
import scala.concurrent.*
import scala.io.Codec
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object TestPlatformCompat {
  @nowarn
  def executeAndWait(body: => Unit)(timeoutSeconds: Option[Int]): Unit =
    // we don't wait in scala.js
    Future(body)(scala.scalajs.concurrent.JSExecutionContext.queue)

  def appendFile(file: Path, content: String)(implicit codec: Codec): Unit =
    NodeFs.appendFileSync(file.toString, content, codec.name)

  @js.native
  @JSImport("fs", JSImport.Namespace)
  private object NodeFs extends js.Object {
    def appendFileSync(path: String, data: String, encoding: String): Unit =
      js.native
  }
}
