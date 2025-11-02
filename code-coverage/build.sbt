ThisBuild / scalaVersion := "3.7.3"
ThisBuild / version := "0.1.0"
ThisBuild / organization := "com.example" // You can change this

lazy val root = project
  .in(file("."))
  .settings(
    name := "code-coverage", // You can change this

    // --- Custom Source Directories ---
    // This tells sbt to look for sources directly in src/main and src/test
    Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "main"),
    Test / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "test"),

    // This tells sbt to also find non-Scala files (like .c files) in src/test
    Test / unmanagedResourceDirectories := Seq(baseDirectory.value / "src" / "test"),

    // --- Library Dependencies ---
    libraryDependencies ++= Seq(
      // Main dependencies
      "com.lihaoyi" %% "os-lib" % "0.11.6",
      "com.lihaoyi" %% "mainargs" % "0.7.7",
      "org.typelevel" %% "cats-parse" % "1.1.0",

      // Test dependencies
      "org.scalactic" %% "scalactic" % "3.2.19" % Test,
      "org.scalatest" %% "scalatest" % "3.2.19" % Test,
      "com.lihaoyi" %% "utest" % "0.9.1" % Test
    ),

    // Tell sbt which test framework(s) to use
    testFrameworks ++= Seq(new TestFramework("utest.runner.Framework"),
      new TestFramework("org.scalatest.tools.Framework"))
  )