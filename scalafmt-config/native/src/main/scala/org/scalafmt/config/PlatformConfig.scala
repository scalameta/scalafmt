package org.scalafmt.config

import metaconfig.*

object PlatformConfig {
  implicit val parser: MetaconfigParser = sconfig.sConfigMetaconfigParser
}
