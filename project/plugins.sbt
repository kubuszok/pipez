// kubuszok plugin (bundles: sbt-git, sbt-scalafmt, sbt-scoverage, sbt-scalajs, sbt-scala-native, sbt-pgp, sbt-ide-settings, sbt-commandmatrix)
// sbt 2.0 has projectMatrix built in; sbt-welcome has no sbt2 build and is no longer bundled.
addSbtPlugin("com.kubuszok" % "sbt-kubuszok" % "0.2.7")
// Hearth is built with Scala Native 0.5.14, newer than the one sbt-kubuszok 0.2.7 bundles (0.5.13).
addSbtPlugin("org.scala-native" % "sbt-scala-native" % "0.5.14")
