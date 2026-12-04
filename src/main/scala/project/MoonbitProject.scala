//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.project

import java.nio.file.{Files, Path, Paths}

import moped._

object MoonbitPlugins {

  // newer toolchains write `moon.mod`; older projects have `moon.mod.json`
  val ModFiles = Seq("moon.mod", "moon.mod.json")

  def isModRoot (dir :Path) = ModFiles.exists(f => Files.exists(dir.resolve(f)))

  /** Roots MoonBit projects at the module directory (the one containing `moon.mod`). Packages
    * within a module have their own `moon.pkg` files, but the language server works per-module. */
  @Plugin class MoonbitRootPlugin extends RootPlugin {
    def checkRoot (root :Path) = if (isModRoot(root)) 1 else -1
  }

  @Plugin class MoonbitLangPlugin extends LangPlugin {
    def suffs (root :Project.Root) = Set("mbt")
    def canActivate (root :Project.Root) = isModRoot(root.path)
    def createClient (proj :Project) = Future.success(new MoonbitLangClient(proj, serverCmd))
  }

  // the MoonBit toolchain installs into ~/.moon/bin, which often isn't on the PATH Moped inherits
  // (e.g. when launched from the Finder), and moon-lsp itself runs `moon` to build and check the
  // project, so we put that dir at the front of the server's PATH rather than just calling
  // moon-lsp by absolute path
  private def serverCmd :Seq[String] = {
    val moonBin = Paths.get(System.getProperty("user.home"), ".moon", "bin")
    val path = (moonBin.toString +: sys.env.get("PATH").toSeq).mkString(":")
    Seq("/usr/bin/env", s"PATH=$path", "moon-lsp", "--stdio")
  }
}

class MoonbitLangClient (proj :Project, serverCmd :Seq[String])
    extends LangClient(proj, serverCmd, None) {

  override def name = "MoonBit"

  // moon-lsp tracks edits to open files (for hover, definition, etc.), but references and rename
  // run off a project index that it only refreshes when notified via didChangeWatchedFiles, and
  // that index reads the files from disk; without that notification it stays as it was when the
  // server started, and renames land in the wrong places
  override def indexesSavedFilesOnly = true
}
