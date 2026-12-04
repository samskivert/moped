enablePlugins(JavaAppPackaging)
// enablePlugins(JDKPackagerPlugin)

lazy val osName = System.getProperty("os.name") match {
  case n if n.startsWith("Linux") => "linux"
  case n if n.startsWith("Mac") => "mac"
  case n if n.startsWith("Windows") => "win"
  case _ => throw new Exception("Unknown platform!")
}

// builds the native shared libraries for the tree-sitter grammars that aren't published as
// prebuilt Java artifacts (see native/tree-sitter-{swift,prisma}, added as git submodules); at
// runtime these are loaded via TSLanguage.load, see grammar.Sitter.loadNative
lazy val buildTreeSitterGrammars = taskKey[Seq[File]](
  "Builds the vendored (swift, prisma, moonbit) tree-sitter native grammar libraries.")

// packages the staged distribution into a macOS .app via jpackage and installs it as
// /Applications/Moped.app; see macapp/ (the icon and file association definitions live there)
lazy val macapp = taskKey[File](
  "Stages the app, packages it into Moped.app via jpackage, and installs it in /Applications.")

// updates an already-installed /Applications/Moped.app in place with freshly staged jars, without
// repackaging the whole .app; much faster than `macapp` for iterating during development
lazy val macupdate = taskKey[Unit](
  "Stages the app and copies the jars/native libs into /Applications/Moped.app in place.")

lazy val root = project.in(file(".")).settings(
  name := "Moped",
  version := "0.1.0-SNAPSHOT",
  scalaVersion := "3.10.1",
  scalacOptions += "-deprecation",
  fork := true,

  resolvers += "Local Maven Repository" at Path.userHome.asFile.toURI.toURL.toString + ".m2/repository",

  libraryDependencies += "com.google.guava" % "guava" % "33.8.0-jre",
  libraryDependencies += "com.googlecode.plist" % "dd-plist" % "1.31",
  libraryDependencies += "com.eclipsesource.minimal-json" % "minimal-json" % "0.9.5",
  libraryDependencies += "org.eclipse.lsp4j" % "org.eclipse.lsp4j" % "1.0.0",
  libraryDependencies += "org.eclipse.lsp4j" % "org.eclipse.lsp4j.websocket.jakarta" % "1.0.0",
  libraryDependencies += "org.glassfish.tyrus.bundles" % "tyrus-standalone-client" % "2.2.2",
  libraryDependencies += "org.reflections" % "reflections" % "0.10.2",
  libraryDependencies += "org.apache.commons" % "commons-compress" % "1.28.0",
  libraryDependencies += "io.github.bonede" % "tree-sitter" % "0.26.6",
  libraryDependencies += "io.github.bonede" % "tree-sitter-python" % "0.25.0",
  libraryDependencies += "io.github.bonede" % "tree-sitter-typescript" % "0.23.2",
  libraryDependencies += "io.github.bonede" % "tree-sitter-tsx" % "0.23.2",
  // DerekStride/tree-sitter-sql; versioned after the upstream gh-pages branch, where that project
  // publishes its generated parser
  libraryDependencies += "io.github.bonede" % "tree-sitter-sql" % "gh-pages-a",

  libraryDependencies ++= Seq("base", "controls", "swing").map(
    m => "org.openjfx" % s"javafx-$m" % "27.0.1.1" classifier osName),
  libraryDependencies += "com.novocode" % "junit-interface" % "0.11" % "test",

  Compile / mainClass := Some("moped.impl.MopedLauncher"),
  Compile / discoveredMainClasses := Seq(),

  buildTreeSitterGrammars := Def.uncached {
    import scala.sys.process.Process
    val log = streams.value.log
    val libExt = osName match {
      case "mac" => "dylib"
      case "win" => "dll"
      case _     => "so"
    }
    // macOS wants -dynamiclib, everyone else wants -shared (mingw on Windows accepts -shared too)
    val sharedFlag = if (osName == "mac") "-dynamiclib" else "-shared"
    // a fixed, sbt-version-independent location (rather than target.value, whose exact layout
    // shifts between sbt versions) so grammar.Sitter.loadNative can find it at runtime without
    // needing to know anything about how the project was built
    val outDir = baseDirectory.value / "native" / "build"
    IO.createDirectory(outDir)

    // returns true if `out` doesn't exist or any of `srcs` is newer than it
    def stale (srcs :Seq[File], out :File) :Boolean =
      !out.exists || srcs.exists(_.lastModified > out.lastModified)

    def build (name :String, grammarDir :File, needsGenerate :Boolean) :File = {
      if (!(grammarDir / "grammar.js").exists) sys.error(
        s"Native grammar submodule for tree-sitter-$name is missing ($grammarDir).\n" +
        "Did you run `git submodule update --init`?")
      val srcDir = grammarDir / "src"
      val parserC = srcDir / "parser.c"
      // regenerate if grammar.js is newer than the (gitignored) generated parser, e.g. because the
      // submodule was moved to a new commit, otherwise we'd keep compiling the old grammar's parser
      if (needsGenerate && stale(Seq(grammarDir / "grammar.js"), parserC)) {
        log.info(s"Generating tree-sitter-$name parser (tree-sitter generate)...")
        if (Process(Seq("tree-sitter", "generate"), grammarDir).! != 0)
          sys.error(s"`tree-sitter generate` failed for tree-sitter-$name; " +
            "is tree-sitter-cli installed? (`brew install tree-sitter-cli`)")
      }
      val scannerC = srcDir / "scanner.c"
      val srcs = Seq(parserC) ++ (if (scannerC.exists) Seq(scannerC) else Seq())
      val out = outDir / s"libtree-sitter-$name.$libExt"
      if (stale(srcs, out)) {
        log.info(s"Compiling tree-sitter-$name -> $out")
        val cmd = Seq("cc", sharedFlag, "-fPIC", "-O2", "-I", srcDir.toString) ++
          srcs.map(_.toString) ++ Seq("-o", out.toString)
        if (Process(cmd).! != 0) sys.error(s"Failed to compile tree-sitter-$name")
      } else log.debug(s"tree-sitter-$name is up to date ($out)")
      out
    }

    val nativeDir = baseDirectory.value / "native"
    Seq(
      build("swift", nativeDir / "tree-sitter-swift", needsGenerate = true),
      build("prisma", nativeDir / "tree-sitter-prisma", needsGenerate = false),
      build("moonbit", nativeDir / "tree-sitter-moonbit", needsGenerate = false),
    )
  },
  Compile / compile := Def.uncached((Compile / compile).dependsOn(buildTreeSitterGrammars).value),

  // include the built tree-sitter native libraries alongside the jars in the staged/packaged
  // distribution (same dir as the jars, so update.sh's `cp lib/*` and the macapp task both pick
  // them up naturally; see grammar.Sitter.loadNative for how they're found at runtime)
  Universal / mappings ++= buildTreeSitterGrammars.value.map(f =>
    fileConverter.value.toVirtualFile(f.toPath) -> s"lib/${f.getName}"),

  macapp := Def.uncached {
    import scala.sys.process.{Process, ProcessLogger}
    if (osName != "mac") sys.error("The macapp task only works on macOS.")

    val log = streams.value.log
    val installDir = file("/Applications/Moped.app")
    // the installed app listens on its own debug port (see the --java-options below); refuse to
    // replace it out from under a running instance
    if (Process(Seq("lsof", "-t", "-i", ":32325", "-sTCP:LISTEN")).!(ProcessLogger(_ => ())) == 0)
      sys.error(s"Moped appears to be running (port 32325 is in use); quit it before running macapp.")

    val stageDir = (Universal / stage).value
    val macappDir = baseDirectory.value / "macapp"
    // jpackage refuses to overwrite an existing app image
    val appDir = macappDir / "Moped.app"
    IO.delete(appDir)

    // includes the jars as well as the native tree-sitter grammar libraries (.dylib) that
    // Universal/mappings places alongside them in stageDir/lib
    val inputDir = macappDir / "input"
    IO.delete(inputDir)
    IO.createDirectory(inputDir)
    (stageDir / "lib").listFiles().foreach(f => IO.copyFile(f, inputDir / f.getName))

    val assocArgs = (macappDir / "assocs").listFiles().filter(_.getName.endsWith(".properties")).
      toSeq.flatMap(f => Seq("--file-associations", s"assocs/${f.getName}"))

    val javaHome = Process(Seq("/usr/libexec/java_home")).!!.trim
    val cmd = Seq(
      s"$javaHome/bin/jpackage",
      // just the .app; jpackage's default (a .dmg) runs a Finder AppleScript to lay out the
      // installer window, which fails on recent macOS, and we install the .app directly anyway
      "--type", "app-image",
      "--input", "input",
      "--icon", "package/macosx/Moped.icns",
      "--name", "Moped",
      "--main-jar", "moped.moped-0.1.0-SNAPSHOT.jar",
      "--main-class", "moped.impl.MopedLauncher",
      "--add-modules", "java.base,java.naming,java.datatransfer,java.desktop,java.compiler," +
        "java.sql,jdk.management,jdk.unsupported,jdk.unsupported.desktop,jdk.charsets",
      "--mac-package-identifier", "com.samskivert.moped",
      // gives the packaged app a distinct debug-socket port from any `sbt run` dev instance
      // (which uses the default port); see impl/Moped.scala and CLAUDE.md
      "--java-options", "-Dmoped.port=32325",
      // JavaFX 27 made Metal the default macOS pipeline; with it, windows sometimes come back
      // from sleep painted solid white (apparently the display-link-after-wake race that
      // JDK-8312198 fixed for AWT's Metal pipeline); the OpenGL-based ES2 pipeline doesn't do that
      "--java-options", "-Dprism.order=es2",
    ) ++ assocArgs ++ Seq("--verbose")

    log.info(s"Running (in $macappDir): ${cmd.mkString(" ")}")
    try { if (Process(cmd, macappDir).! != 0) sys.error("jpackage failed") }
    finally IO.delete(inputDir)

    // replace the installed app; ditto (rather than IO.copyDirectory) preserves the bundle's
    // symlinks, permissions and code signature
    log.info(s"Installing $appDir -> $installDir")
    IO.delete(installDir)
    if (Process(Seq("ditto", appDir.toString, installDir.toString)).! != 0)
      sys.error(s"Failed to copy $appDir to $installDir")
    installDir
  },

  macupdate := Def.uncached {
    if (osName != "mac") sys.error("The macupdate task only works on macOS.")

    val log = streams.value.log
    val stageDir = (Universal / stage).value
    val appDir = file("/Applications/Moped.app/Contents/app")
    if (!appDir.exists) sys.error(s"$appDir does not exist; is Moped.app installed?")

    log.info(s"Copying staged jars/native libs into $appDir...")
    (stageDir / "lib").listFiles().foreach(f => IO.copyFile(f, appDir / f.getName))
  }
)
