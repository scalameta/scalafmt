package org.scalafmt.rewrite

import scala.meta.tokens.Token as T

sealed abstract class TokenPatch(val tok: T) {
  def newTok: String
}

object TokenPatch {
  final case class Remove(override val tok: T) extends TokenPatch(tok) {
    override def newTok: String = ""
  }
  final case class Replace(override val tok: T, override val newTok: String)
      extends TokenPatch(tok)
  def AddRight(tok: T, toAdd: String, keepTok: Boolean = false): TokenPatch =
    Add(tok, "", toAdd, keepTok)
  def AddLeft(tok: T, toAdd: String, keepTok: Boolean = false): TokenPatch =
    Add(tok, toAdd, "", keepTok)
  private final case class Add(
      override val tok: T,
      addLeft: String,
      addRight: String,
      keepTok: Boolean,
  ) extends TokenPatch(tok) {
    override def newTok: String =
      s"""$addLeft${if (keepTok) tok else ""}$addRight"""
  }

  @annotation.tailrec
  def merge(a: TokenPatch, b: TokenPatch): TokenPatch = {
    def fail() = sys.error(
      s"""|Can't merge token patches:
          |1. $a
          |2. $b""".stripMargin,
    )
    a match {
      case a: Add => b match {
          case b: Add =>
            val keep = a.keepTok && b.keepTok
            Add(a.tok, a.addLeft + b.addLeft, a.addRight + b.addRight, keep)
          case _ => merge(b, a)
        }
      case _: Remove => b match {
          case b: Add => b.copy(keepTok = false)
          case _: Remove => a
          case _ => fail()
        }
      case _ => fail()
    }
  }

}
