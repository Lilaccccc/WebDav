ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "com.example"
ThisBuild / version := "0.1.0"
ThisBuild / versionScheme := Some("early-semver")

lazy val http4sVersion = "0.23.39"
lazy val catsEffectVersion = "3.7.1"
lazy val fs2Version = "3.15.0"
lazy val pureconfigVersion = "0.17.12"
lazy val scalaXmlVersion = "2.5.0"
lazy val log4catsVersion = "2.8.0"
lazy val logbackVersion = "1.5.38"
lazy val munitCatsEffectVersion = "2.2.1"

lazy val root = project
  .in(file("."))
  .settings(
    name := "scala-webdav",
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      "-encoding",
      "utf8"
    ),
    // conf/ 是唯一配置来源：既作为外部可覆盖文件，也进 classpath 作为默认值
    Compile / unmanagedResourceDirectories += baseDirectory.value / "conf",
    Compile / mainClass := Some("com.example.webdav.Main"),
    // 打包命令：sbt assembly
    // 启动命令（Linux）：WEBDAV_PASSWORD=123456 java -jar scala-webdav-assembly-0.1.0.jar
    // 启动命令（Windows）：set WEBDAV_PASSWORD=123456 && java -jar scala-webdav-assembly-0.1.0.jar
    assembly / mainClass := Some("com.example.webdav.Main"),
    assembly / assemblyMergeStrategy := {
      case "reference.conf"                             => MergeStrategy.concat
      case "META-INF/MANIFEST.MF"                       => MergeStrategy.discard
      case "META-INF/versions/9/module-info.class"      => MergeStrategy.discard
      case "module-info.class"                          => MergeStrategy.discard
      case path if path.endsWith("/module-info.class")  => MergeStrategy.discard
      case _                                            => MergeStrategy.first
    },
    libraryDependencies ++= Seq(
      // HTTP Server
      "org.http4s" %% "http4s-ember-server" % http4sVersion,
      "org.http4s" %% "http4s-dsl" % http4sVersion,

      // Functional Effect
      "org.typelevel" %% "cats-effect" % catsEffectVersion,
      "co.fs2" %% "fs2-core" % fs2Version,
      "co.fs2" %% "fs2-io" % fs2Version,

      // Configuration
      "com.github.pureconfig" %% "pureconfig-core" % pureconfigVersion,

      // XML
      "org.scala-lang.modules" %% "scala-xml" % scalaXmlVersion,

      // Logging
      "org.typelevel" %% "log4cats-slf4j" % log4catsVersion,
      "ch.qos.logback" % "logback-classic" % logbackVersion,

      // Testing
      "org.typelevel" %% "munit-cats-effect" % munitCatsEffectVersion % Test,
      "org.http4s" %% "http4s-ember-client" % http4sVersion % Test
    )
  )
