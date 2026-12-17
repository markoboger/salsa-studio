import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / scalaVersion := "3.3.7"
ThisBuild / organization := "de.markoboger.salsa"
ThisBuild / version      := "0.1.0-SNAPSHOT"

lazy val common = Seq(
  scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
  libraryDependencies ++= Seq(
    "org.scalatest"     %%% "scalatest"       % "3.2.19"   % Test,
    "org.scalatestplus" %%% "scalacheck-1-18" % "3.2.19.0" % Test
  )
)

lazy val root = project
  .in(file("."))
  .aggregate(dsl, figures, engine, web, mocapSpike)
  .settings(name := "salsa-studio", publish / skip := true)

/** AST, DSL syntax, validation and the Timeline compiler. Pure Scala, no browser APIs. */
lazy val dsl = project
  .in(file("modules/dsl"))
  .enablePlugins(ScalaJSPlugin)
  .settings(common, name := "salsa-dsl")

/** Marko's figures, written in the DSL. This is the module that is edited live. */
lazy val figures = project
  .in(file("modules/figures"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(dsl)
  .settings(common, name := "salsa-figures")

/** Beat clock, click scheduling, timeline player, pose computation (IK seam), playback state codec. */
lazy val engine = project
  .in(file("modules/engine"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(dsl)
  .settings(common, name := "salsa-engine")

/** Browser entry point: Three.js facades, scene, mannequins, Web Audio click track, UI. */
lazy val web = project
  .in(file("modules/web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(figures, engine)
  .settings(
    common,
    name := "salsa-web",
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("salsa")))
    },
    libraryDependencies += "org.scala-js" %%% "scalajs-dom" % "2.8.1"
  )

/** Spike (motion capture): a separate viewer page (web/mocap.html) that plays captured dancers from a GLB, steered by
  * CapturedFigure bindings of the DSL figures. Kept apart from web so the studio itself is unchanged.
  */
lazy val mocapSpike = project
  .in(file("modules/mocap-spike"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(figures, engine)
  .settings(
    common,
    name := "salsa-mocap-spike",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("salsa.mocap.MocapSpikeMain"),
    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule) },
    libraryDependencies += "org.scala-js" %%% "scalajs-dom" % "2.8.1"
  )
