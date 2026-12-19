lazy val scalaVersionsJVM = Seq("3.7.4", "2.13.18", "2.12.21", "2.11.12", "2.10.7")
lazy val scalaVersionsSN  = Seq("2.13.18", "2.12.21")
lazy val scalaVersionsJS  = Seq("3.3.8", "2.13.18", "2.12.21")

lazy val scalaTestVersion = "3.2.20"

val snapshotVersion = sys.env.get("SNAPSHOT_VERSION")

// To prevent double-testing and double-publishing when using "+" operator in SBT
// https://www.scala-sbt.org/1.x/docs/Cross-Build.html#Cross+building+a+project+statefully
crossScalaVersions := Nil

lazy val commonSettings = Seq(
  organization := "org.rogach",
  name := "scallop",
  version := {
    snapshotVersion.getOrElse {
      val versionRegexp = """\d+\.\d+\.\d+(-[^"]+)?""".r
      val libraryDependenciesString: String = {
        val io = scala.io.Source.fromFile("README.md")
        try {
          io.getLines().filter(_.contains("libraryDependencies")).mkString
        } finally {
          io.close()
        }
      }
      versionRegexp.findFirstIn(libraryDependenciesString).get
    }
  },
  scalacOptions ++= Seq(
    "-deprecation",
    "-unchecked",
    "-feature",
    "-language:existentials,implicitConversions",
  ),
  scalacOptions ++= {
    if (scalaVersion.value.startsWith("3.")) Nil
    else Seq("-Xlint")
  },
  Compile / unmanagedSourceDirectories += {
    val base = baseDirectory.value.getParentFile / "src" / "main"
    CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((3, _)) =>
        base / "scala-2.13+"
      case Some((2, v)) if v >= 13 =>
        base / "scala-2.13+"
      case _ =>
        base / "scala-2.13-"
    }
  },
  licenses := Seq(
    "MIT License" -> uri("http://www.opensource.org/licenses/mit-license.php")
  ),
  homepage := Some(uri("https://github.com/scallop/scallop")),
  scmInfo := Some(
    ScmInfo(
      browseUrl = uri("http://github.com/scallop/scallop"),
      connection = "scm:git:git@github.com:scallop/scallop.git"
    )
  ),
  Compile / boilerplateSource := baseDirectory.value.getParentFile / "src" / "main" / "boilerplate",
  pomExtra := (
    <developers>
      <developer>
        <id>rogach</id>
        <name>Platon Pronko</name>
        <url>http://rogach.org</url>
      </developer>
    </developers>
  ),
  pomIncludeRepository := { x => false },
  publishTo := {
    if (snapshotVersion.isDefined) {
      Some("snapshots" at "https://oss.sonatype.org/content/repositories/snapshots")
    } else {
      Some("releases" at "https://ossrh-staging-api.central.sonatype.com/service/local/staging/deploy/maven2")
    }
  },
  publishMavenStyle := true,
  Test / publishArtifact := false,
  Compile / doc / scalacOptions ++= {
    if (scalaVersion.value.startsWith("3.")) Nil
    else Opts.doc.sourceUrl("https://github.com/scallop/scallop/blob/develop/€{FILE_PATH}.scala")
  },
  Test / parallelExecution := false,
  SiteScaladoc / siteSubdirName := "",
  git.remoteRepo := "git@github.com:scallop/scallop.git",
)

lazy val scallop =
  crossProject(JVMPlatform, NativePlatform, JSPlatform)
  .crossType(new sbtcrossproject.CrossType { // like CrossType.Full, but with shared sources in root
    def projectDir(crossBase: File, projectType: String): File =
      crossBase / projectType
    def projectDir(crossBase: File, platform: sbtcrossproject.Platform): File =
      crossBase / platform.identifier
    def sharedSrcDir(projectBase: File, conf: String): Option[File] =
      Some(projectBase.getParentFile / "src" / conf / "scala")
  })
  .in(file("."))
  .settings(commonSettings)
  .enablePlugins(SiteScaladocPlugin, GhpagesPlugin)
  .configure(_.enablePlugins(spray.boilerplate.BoilerplatePlugin))
  .jvmSettings(
    crossScalaVersions  := scalaVersionsJVM,
    scalaVersion        := scalaVersionsJVM.head,
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % scalaTestVersion % Test
    ),
    // fix for paths to source files in scaladoc
    Compile / doc := {
      import sys.process._
      Seq("bash","-c",""" for x in $(find jvm/target/scala-2.13/api/ -type f); do sed -i "s_`pwd`/__" $x; done """).!
      (Compile / doc).value
    },
  )
  .nativeSettings(
    crossScalaVersions := scalaVersionsSN,
    scalaVersion       := scalaVersionsSN.head,
    evictionErrorLevel := Level.Warn,
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % scalaTestVersion % Test
    ),
  )
  .jsSettings(
    crossScalaVersions := scalaVersionsJS,
    scalaVersion       := scalaVersionsJS.head,
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % scalaTestVersion % Test
    ),
  )
