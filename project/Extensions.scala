// scalafmt: { maxColumn = 120 }

import sbt.*
import sbt.Keys.*

import scala.scalanative.build.Mode
import scala.scalanative.sbtplugin.ScalaNativePlugin.autoImport.*

import org.scalajs.linker.interface.{ESVersion, ModuleKind}
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

import sbtmatrixsources.ProjectMatrixRows.*

object Extensions {

  import Dependencies.*

  // Leaves the JVM/2.13 cell unsuffixed; left alone a matrix unsuffixes JVM/Scala 3.
  def bareAxes: Seq[VirtualAxis] = Seq(VirtualAxis.jvm, VirtualAxis.scalaABIVersion(scala213))

  // sbt runs a `;`-separated list; the leading separator is required
  def tasks(ts: Seq[String]): String = ts.mkString("; ", "; ", "")

  def tasksOf(p: Project, ts: String*): Seq[String] = ts.map(t => s"${p.id}/$t")

  /* `++<version>` selects no row, so every version gets its own alias. Cell ids are generated, so
   * the names are taken from them rather than spelled out. */
  def testAliases(versions: Seq[String], matrices: ProjectMatrix*): Seq[Setting[?]] = versions.flatMap { v =>
    def alias(name: String, f: ProjectMatrix => ProjectFinder) = addCommandAlias(
      s"test-$name-${VirtualAxis.scalaABIVersion(v).idSuffix}",
      tasks(matrices.map(m => s"${f(m)(v).id}/testFull")),
    )
    alias("jvm", _.jvm) ++ alias("js", _.js) ++ alias("native", _.native)
  }

  /* `bspEnabled := false` leaves a row out of the BSP workspace, so an IDE does not import it.
   * IntelliJ can't load multiple versions, though, so force 2.13 if `ide.scala` is absent. */
  private val ideScala = {
    val prop = sys.props.getOrElse("ide.scala", "").trim
    if (prop.nonEmpty) Some(prop)
    else if (sys.props.contains("idea.managed")) Some(scala213) // this looks like IntelliJ
    else None
  }

  // a compiler of a Scala version we do not release on only warns
  private def fatalWarnings(version: String): Seq[Setting[?]] =
    if (scalaVersions.contains(version)) {
      val opt = if (version == scala212) "-Xfatal-warnings" else "-Werror"
      val docs = if (version.startsWith("3.")) Nil else Seq(Compile / doc) // Scaladoc 3 skips -Werror
      (Seq(Compile / compile, Test / compile) ++ docs).map(_ / scalacOptions += opt)
    } else Nil

  /* Scala 2 accepts the Scala 3 syntax that the formatter writes. 2.13 keeps its own semantics, since the Scala 3 ones
   * change the binary API that we publish. 2.12 warns where a wildcard import brings in a package object's `package`
   * member that ours shadows, since 2.13 resolves it differently. Unimporting it would fail Scala 3's `-Wunused`. */
  private def xsource3Settings(version: String): Seq[Setting[?]] =
    if (!version.startsWith("2.")) Nil
    else if (!version.startsWith("2.12.")) Seq(scalacOptions += "-Xsource:3")
    else Seq(scalacOptions ++= Seq("-Xsource:3", "-Wconf:msg=shadowed by org.scalafmt.config.package:s"))

  // Scaladoc 3 warns that it does not support -Xplugin, which Scala Native adds
  private def scaladoc3Settings(version: String): Seq[Setting[?]] =
    if (version.startsWith("3.")) Seq(Compile / doc / scalacOptions ~= (_.filterNot(_.startsWith("-Xplugin:"))))
    else Nil

  // this build exposes every platform; one that does not names its own set
  private val defaultPlatforms = Set.empty[String]

  // an empty set is no filter, so every platform
  private val idePlatforms = sys.props.get("ide.platform")
    .fold(defaultPlatforms)(_.split(',').map(_.trim).filter(_.nonEmpty).toSet)

  // only ever disables a row, so it never overrides another setting
  private def ideSkip(platform: VirtualAxis.PlatformAxis, version: String): Seq[Setting[?]] = {
    val skip = idePlatforms.nonEmpty && !idePlatforms(platform.value) ||
      version.nonEmpty && ideScala.exists(s => s != version && s != CrossVersion.binaryScalaVersion(version))
    if (skip) Seq(bspEnabled := false) else Nil
  }

  def isScalaVer(ver: String) = Def.setting(scalaBinaryVersion.value == ver)
  def isScala212 = isScalaVer("2.12")
  def isScala213 = isScalaVer("2.13")
  def isScala3 = isScalaVer("3")
  def isScala3_3 = Def.setting(scalaVersion.value.startsWith("3.3."))
  def isJvm = Def.setting(virtualAxes.value.contains(VirtualAxis.jvm))

  val unpublished = publish / skip := true

  lazy val sharedTestSettings = Seq(libraryDependencies += munit.value % Test)

  // Scaladoc reports deprecations too, so doc needs the same silencer as compile
  private val silenceDeprecation = Def
    .setting(if (isScala212.value) "-deprecation:false" else "-Wconf:cat=deprecation:silent")

  val scalacJvmOptions = Def.setting {
    val opts = Seq.newBuilder[String]

    if (isScala213.value) opts += "-Ymacro-annotations"

    opts += silenceDeprecation.value

    if (isScala3.value) opts += "-Wunused:all"
    else if (isScala213.value) opts += "-Wunused:imports,privates,locals,patvars,implicits,explicits,params"
    else opts += "-Ywarn-unused:imports,privates,locals,patvars,implicits"

    // Scala 3.8 accepts no output version below 17
    if (isScala3.value) opts += "-java-output-version:17" else opts ++= Seq("-target:8", "-release:8")

    // only the JVM needs it, and Scala Native 0.5.12 crashes on it (scala-native#4869)
    if (isScala3_3.value && isJvm.value) opts += "-Yfuture-lazy-vals"

    opts.result()
  }

  // javac 21+ warns that release 8 is obsolete
  val javacSettings = javacOptions ++= Seq("--release", "8", "-Xlint:-options", "-Werror")

  val scalacSettings = Def.settings(
    javacSettings,
    Compile / compile / scalacOptions ++= scalacJvmOptions.value,
    Test / compile / scalacOptions ++= scalacJvmOptions.value,
    Compile / doc / scalacOptions ++= {
      val opt = silenceDeprecation.value
      if (isScala3.value) Nil else Seq(opt) // Scaladoc 3 skips -Wconf
    },
  )

  lazy val scalaJsSettings = Seq(
    // to support Node.JS functionality
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule)),
    // to support MULTILINE in regex
    scalaJSLinkerConfig ~= (_.withESFeatures(_.withESVersion(ESVersion.ES2018))),
  )

  lazy val scalaNativeConfig = nativeConfig ~= { _.withMode(Mode.releaseFull) }

  def parallelCollections = libraryDependencies ++=
    { if (!isScala213.value) Nil else Seq("org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0") }

  lazy val communityTestsSettings: Seq[Def.Setting[?]] = Def.settings(
    unpublished,
    scalacSettings,
    sharedTestSettings,
    javaOptions += "-Dfile.encoding=UTF8",
    // a suite's buffered output has gone missing on CI, and the counts with it
    Test / logBuffered := false,
  )

  // `projectMatrix` reads the name of the val it is assigned to, so it arrives as the receiver
  implicit class ProjectMatrixExtensions(private val self: ProjectMatrix) extends AnyVal {

    def apply(name: String, axes: VirtualAxis*): ProjectMatrix = {
      val axesToUse = if (axes.isEmpty) bareAxes else axes
      // off `in`'s result, not `self`: until then the base is still the val name
      self.in(file(name)).defaultAxes(axesToUse *)
    }

    // one row at a time, so each one knows the version it is built for
    def crossJvm(ss: Def.SettingsDefinition*): ProjectMatrix = cross(VirtualAxis.jvm, scalaVersions, ss)

    def crossJs(ss: Def.SettingsDefinition*): ProjectMatrix = cross(VirtualAxis.js, scalaVersions, ss)

    def crossNative(ss: Def.SettingsDefinition*): ProjectMatrix = cross(VirtualAxis.native, scalaVersions, ss)

    // a JVM row for Java-only sources, carrying no Scala version
    def crossJvmJava(ss: Def.SettingsDefinition*): ProjectMatrix = self
      .addPlatforms(VirtualAxis.jvm)(CrossVersionAxes())(_.settings(platformRoots(VirtualAxis.jvm, "", ss)))

    // a JVM row for a project that does not cross-build
    def crossJvmAt(version: String): ProjectMatrix = cross(VirtualAxis.jvm, Seq(version), Nil)

    // a row that needs the cell itself, not just its settings
    def crossJvmRow(versions: String*)(configure: String => Project => Project): ProjectMatrix = self
      .addPlatformsBy(VirtualAxis.jvm)(CrossVersionAxes.abi(versions *))((p, v) =>
        configure(v.scalaVersion)(_).settings(platformRoots(p, v.scalaVersion, Nil)),
      )

    def crossAll: ProjectMatrix = self.crossJvm().crossJs().crossNative()

    def crossJsNative: ProjectMatrix = self.crossJs().crossNative()

    def crossJvmNative(nativeOnly: Def.SettingsDefinition*): ProjectMatrix = self.crossJvm().crossNative(nativeOnly *)

    def communityTest: ProjectMatrix = self.settings(communityTestsSettings).crossJvmNative(scalaNativeConfig)

    private def platformRoots(platform: VirtualAxis.PlatformAxis, version: String, ss: Seq[Def.SettingsDefinition]) =
      ideSkip(platform, version) ++ fatalWarnings(version) ++ xsource3Settings(version) ++ scaladoc3Settings(version) ++
        ss.flatMap(_.settings)

    private def cross(platform: VirtualAxis.PlatformAxis, versions: Seq[String], ss: Seq[Def.SettingsDefinition]) = self
      .addPlatformsBy(platform)(CrossVersionAxes.abi(versions *))((p, v) =>
        _.settings(platformRoots(p, v.scalaVersion, ss)),
      )

  }

}
