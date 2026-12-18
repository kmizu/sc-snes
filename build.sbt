name := "sc-snes"
version := "0.2.2"
scalaVersion := "3.8.4"
Compile / mainClass := Some("scsnes.Main")
Compile / run / fork := true
Test / fork := true
Test / parallelExecution := false
Test / javaOptions += "-Dscsnes.firmware=" + (target.value / "test-firmware").getAbsolutePath
javaOptions ++= Seq("-Dfile.encoding=UTF-8", "--enable-native-access=ALL-UNNAMED")

// sbt runs from a temporary jar directory. Keep the packaged app's DLL
// search confined to its own directory and explicitly set the development path.
Compile / run / javaOptions += "-Dscsnes.native=" + (baseDirectory.value / "native").getAbsolutePath
Test / javaOptions += "-Dscsnes.native=" + (baseDirectory.value / "native").getAbsolutePath

libraryDependencies ++= Seq("base", "graphics", "controls").map { m =>
  "org.openjfx" % ("javafx-" + m) % "25.0.5" classifier "win"
} ++ Seq(
  "net.java.dev.jna" % "jna" % "5.17.0",
  "com.google.code.gson" % "gson" % "2.13.2" % Test,
  "org.scalameta" %% "munit" % "1.1.1" % Test
)

lazy val stage = taskKey[File]("Gather runtime jars and native libraries for jpackage")
stage := {
  val out = target.value / "app"
  IO.write(target.value / "app-version.txt", version.value)
  IO.delete(out)
  IO.createDirectory(out)
  val jar = (Compile / packageBin).value
  IO.copyFile(jar, out / "sc-snes.jar")
  (Runtime / dependencyClasspath).value.files.filter(_.isFile).foreach { file =>
    IO.copyFile(file, out / file.getName)
  }
  IO.copyDirectory(baseDirectory.value / "native", out / "native")
  IO.copyDirectory(baseDirectory.value / "licenses", out / "licenses")
  out
}
