name := "adventofcode"

version := "0.1"

scalaVersion := "3.10.1"
scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-explain",
  "-explain-types",
)

// TODO: unnecessary for scalameter because it exists on maven central?
//resolvers += "Sonatype OSS Snapshots" at
//  "https://oss.sonatype.org/content/repositories/snapshots"

libraryDependencies += "org.scalactic" %% "scalactic" % "3.2.20"
libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.20" % "test"
libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.20.0" % "test"
libraryDependencies += "org.scalatestplus" %% "scalacheck-1-20" % "3.2.20.0" % "test"
libraryDependencies += "org.scala-lang.modules" %% "scala-parser-combinators" % "2.5.0"
libraryDependencies += "com.lihaoyi" %% "ujson" % "4.4.3"
libraryDependencies += "tools.aqua" % "z3-turnkey" % "5.3.3"
libraryDependencies += "io.github.hughsimpson" %% "scalameter" % "0.22.1" % "test" // Scala 3 compatible scalameter fork

// TODO: scalameter tests don't work in SBT
//testFrameworks += new TestFramework("org.scalameter.ScalaMeterFramework")
//logBuffered := false
//parallelExecution in Test := false

