//
// Moped - my own private IDE-aho
// https://github.com/samskivert/moped/blob/master/LICENSE

package moped.impl

import scala.jdk.CollectionConverters._

import java.awt.Desktop
import java.io.File
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.Executors
import java.util.{List => JList, ArrayList, Timer, TimerTask}
import scala.util.control.NonFatal
import javafx.animation.{KeyFrame, Timeline}
import javafx.application.{Application, Platform}
import javafx.event.{ActionEvent, EventHandler}
import javafx.stage.Stage
import javafx.util.Duration

import moped._
import moped.util.Errors

class Moped extends Application with Editor {
  private val pool = Executors.newCachedThreadPool() // TODO: config

  /** A signal emitted when a message is appended to the log. Because logging is app-global, but
    * buffers are associated with a particular editor pane, we just have every editor pane create a
    * *messages* buffer which appends anything it hears from the global log to itself. */
  val log = Signal[String]()

  val logger = new Logger {
    override def log (msg :String) :Unit = Platform.runLater(new Runnable() {
      override def run = doLog(msg)
    })
    override def log (msg :String, exn :Throwable) :Unit = Platform.runLater(new Runnable() {
      override def run = { doLog(msg) ; doLog(Errors.stackTraceToString(exn)) }
    })
    private def doLog (msg :String) :Unit = {
      debugLog(msg)
      Moped.this.log.emit(msg)
    }
  }

  val timer = new Timer("Moped Timer", true)

  val clipboard = new Clipboard {
    import javafx.scene.input.{Clipboard, ClipboardContent}
    private val sysclip = Clipboard.getSystemClipboard
    def read :Option[String] =
      if (sysclip.hasString) Some(sysclip.getString) else None
    def set (text :String) = {
      val cc = new ClipboardContent()
      cc.putString(text)
      sysclip.setContent(cc)
    }
  }

  val uiScheduler = new Scheduler {
    override def execute (op :Runnable) = Platform.runLater(op)
    override def schedule (delay :Long, op :Runnable) = {
      var canceled = false
      new Timeline(new KeyFrame(Duration.millis(delay.toDouble), new EventHandler[ActionEvent]() {
        override def handle (event :ActionEvent) = if (!canceled) op.run()
      })).play()
      Closeable({ canceled = true })
    }
  }
  val bgScheduler = new Scheduler() {
    override def execute (op :Runnable) = pool.execute(op)
    override def schedule (delay :Long, op :Runnable) = {
      val task = new TimerTask() { override def run () = op.run() }
      timer.schedule(task, delay)
      Closeable({ task.cancel() })
    }
  }
  private def handleError (err :Throwable) = logger.log(Errors.stackTraceToString(err))
  override val exec = new Executor(uiScheduler, bgScheduler, handleError, Some(pool))

  val server = new Server(this)
  val pkgMgr = new PackageManager(logger)
  val wspMgr = new WorkspaceManager(this)
  val svcMgr = new ServiceManager(this)
  val cfgMgr = svcMgr.injectInstance(classOf[ConfigManager], Nil)

  val configScope = Config.Scope("global", pkgMgr.metaDir, None)
  state[Config.Scope]() = configScope

  /** If debug logging is enabled, writes `msg` to console, otherwise noops. */
  val debugLog = if (java.lang.Boolean.getBoolean("moped.debug")) (msg :String) => println(msg)
                 else (msg :String) => ()

  override def start (stage :Stage) :Unit = {
    // round up exceptions thrown from runnables sent to Platform.runLater
    Thread.currentThread.setUncaughtExceptionHandler((thread, err) => handleError(err))
    // we have to defer resolution of auto-load services until the above constructors have
    // completed; always there are a twisty maze of initialization dependencies
    svcMgr.resolveAutoLoads()
    // create the starting editor and visit therein the starting files
    val argvFiles = getParameters.getRaw.asScala map wspMgr.resolve
    wspMgr.visit(stage, argvFiles ++ Moped.openFiles())
    // listen for open files events
    Moped.openFiles.via(uiScheduler).onValue { _.foreach(wspMgr.visit) }
    // start our command server
    server.start()
  }

  override def stop () :Unit = {
    svcMgr.shutdown();
    pool.shutdown()
  }

  //
  // Editor API

  override val workspaceOpened :Signal[Workspace] = Utils.safeSignal[Workspace](logger)
  override def config = cfgMgr.editorConfig(configScope)
  override def showURL (url :String) = {
    // getHostSevices.showDocument is very crashy on Mac OS X right now, so avoid it
    if (System.getProperty("os.name") != "Mac OS X") getHostServices.showDocument(url)
    else Runtime.getRuntime.exec(Array("open", url))
  }
}

object Moped {

  /** The port on which [Server] listens for commands. Defaults to 32324, which is what a plain
    * `sbt run` dev/test instance uses. The packaged app (see `macapp/create.sh`) overrides this to
    * a different port via the `moped.port` system property, so a dev/test instance launched via
    * `sbt run` never collides with (or gets its `open`/debug commands silently forwarded to) your
    * regular running editor. Can also be overridden via the `MOPED_PORT` environment variable. */
  final val Port = (Option(System.getProperty("moped.port")) orElse
                     Option(System.getenv("MOPED_PORT")) getOrElse "32324").toInt

  /** Files received via 'open files' events. These may arrive long before JavaFX is ready to run,
    * so we register a handler immediately in main() and buffer files in this reactive value. This
    * catches the event that comes in when a macOS app is opened with initial files. */
  val openFiles = Value(Seq[Path]())

  def main (args :Array[String]) :Unit = {
    try {
      Desktop.getDesktop.setOpenFileHandler(
        // we force an update here because the last open files request may be the exact same path
        // in which case we still want to overwrite it and notify the listener; we could clear the
        // value out after it's processed, but this is more expedient; rigor!
        event => openFiles.updateForce(event.getFiles.asScala.map(_.toPath).toSeq)
      )
    } catch {
      case uoe :UnsupportedOperationException => // oh well
      case NonFatal(t) => t.printStackTrace(System.err)
    }
    // if there's already a Moped instance running, pass our args to it and exit; otherwise launch
    // our fully operational mothership
    if (!sendFiles(args)) {
      Application.launch(classOf[Moped], args*)
      // launch() returns once JavaFX has shut down (and `stop` has run), but the JVM won't exit
      // until all non-daemon threads have: using `Desktop` (above) starts AWT, whose AWT-Shutdown
      // thread can then hang around for many seconds (we've seen 5 to 40+) before it decides
      // AWT is idle, during which time we're still bound to our server port (so a new Moped will
      // try to hand its files off to us), and macOS shows us as running in the Dock; so just exit
      System.exit(0)
    }
  }

  private def sendFiles (args :Array[String]) :Boolean = {
    import java.io.{IOException, OutputStreamWriter, PrintWriter}
    import java.net.{ConnectException, Socket, InetSocketAddress}

    try {
      val sock = new Socket()
      sock.connect(new InetSocketAddress("localhost", Port), 2000)
      val out = new PrintWriter(new OutputStreamWriter(sock.getOutputStream(), "UTF-8"))
      val cwd = Paths.get(System.getProperty("user.dir"))
      args foreach { file => out.println(s"open ${cwd.resolve(Paths.get(file))}") }
      out.close()
      sock.close()
      true
    } catch {
      case e :ConnectException => false
      case NonFatal(e) => e.printStackTrace(System.err) ; false
    }
  }
}
