package org.scalafmt.config

import metaconfig.*

/** A kind of failure to format one file. */
sealed abstract class FailureKind

object FailureKind {

  /** scalameta cannot tokenize or parse the file in its dialect */
  case object parse extends FailureKind

  /** any other failure to format the file */
  case object format extends FailureKind

  val all: Seq[sourcecode.Text[FailureKind]] = Seq(parse, format)

  implicit val codec: ConfCodecEx[FailureKind] = ConfCodecEx
    .oneOf[FailureKind](all*)

  private val booleanDecoder = ConfDecoderEx[Boolean]
  private val allConf = Conf.Lst(all.map(x => Conf.Str(x.source)))

  /** Accepts `all`; also a boolean, for configs written before v3.12.0. */
  implicit val seqDecoder: ConfDecoderEx[Seq[FailureKind]] = ConfDecoderExT
    .canBuildSeq[FailureKind, Seq].contramap {
      case Conf.Str("all") => allConf
      case conf => booleanDecoder.convert(conf) match {
          case x: Conf.Bool => if (x.value) allConf else Conf.Lst(Nil)
          case _ => conf
        }
    }

}
