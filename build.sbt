version      := Version.version
scalaVersion := Version.scala

lazy val root =
  project
    .in(file("."))
    .settings(
      name           := "Advent of Code",
      normalizedName := "advent-of-code",
      description    := "My solutions to the Advent of Code puzzles"
    )
    .settings(Aliasses.common)
    .aggregate(
      aoc2023,
      aoc2024,
      aoc2026,
      utilities
    )

lazy val aoc2023 =
  project
    .in(file("2023"))
    .dependsOn(utilities)
    .settings(Settings.common ++ Settings.imports)
    .settings(libraryDependencies ++= Dependencies.common ++ Dependencies.test)

lazy val aoc2024 =
  project
    .in(file("2024"))
    .dependsOn(utilities)
    .settings(Settings.common ++ Settings.imports)
    .settings(libraryDependencies ++= Dependencies.common ++ Dependencies.test)

lazy val aoc2026 =
  project
    .in(file("2026"))
    .dependsOn(utilities)
    .settings(Settings.common ++ Settings.imports)
    .settings(libraryDependencies ++= Dependencies.common ++ Dependencies.test)

lazy val utilities =
  project
    .in(file("utilities"))
    .settings(Settings.common ++ Settings.imports)
    .settings(libraryDependencies ++= Dependencies.common ++ Dependencies.test)

watchBeforeCommand := Watch.clearScreen

Global / concurrentRestrictions += Tags.limit(Tags.Test, 1)
