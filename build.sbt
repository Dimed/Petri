name := "bank-system"
version := "0.1"
scalaVersion := "3.3.1"

libraryDependencies ++= Seq(
  "com.typesafe.akka" %% "akka-actor-typed"         % "2.8.0",
  "com.typesafe.akka" %% "akka-actor-testkit-typed" % "2.8.0" % Test,
  "org.scalatest"     %% "scalatest"                % "3.2.15" % Test,
  "ch.qos.logback"     % "logback-classic"          % "1.4.7"
)