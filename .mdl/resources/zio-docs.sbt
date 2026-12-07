lazy val docs = project
  .in(file("izumi-reflect-docs"))
  .settings(
    publish / skip := true,
    moduleName := "izumi-reflect-docs",
    scalacOptions -= "-Yno-imports",
    scalacOptions -= "-Xfatal-warnings",
    projectName := "izumi-reflect",
    mainModuleName                             := "izumi-reflect",
    projectStage                               := ProjectStage.ProductionReady,
    // The docs job fetches the tags, so @VERSION@ is the latest release. Keep the
    // npm package version as before: the release version on a release tag build,
    // a hash version (YYYY.M.D-<sha>) on develop, which would otherwise try to
    // publish the latest release's version again.
    docsVersioningScheme := {
      if (sys.env.get("GITHUB_REF").exists(_.startsWith("refs/tags/v")))
        zio.sbt.WebsitePlugin.VersioningScheme.SemanticVersioning
      else zio.sbt.WebsitePlugin.VersioningScheme.HashVersioning
    },
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio"            % V.zio,
      "dev.zio" %% "zio-sbt-source" % V.zio_sbt_source
    ),
  )
  .dependsOn(LocalProject("izumi-reflectJVM"))
  .enablePlugins(WebsitePlugin)