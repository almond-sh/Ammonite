package ammonite.repl.bsp

import java.io.{BufferedInputStream, IOException}
import java.nio.channels.{ServerSocketChannel, SocketChannel}
import java.nio.file.attribute.{BasicFileAttributes, PosixFilePermissions}
import java.nio.file.{Files, LinkOption, Path, Paths}
import java.util.concurrent.{
  ExecutorService,
  Executors,
  LinkedBlockingQueue,
  RejectedExecutionException,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit
}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import ammonite.runtime.{Frame, FrameOutputs}
import ch.epfl.scala.bsp4j.{
  BuildClient,
  BuildTargetEvent,
  BuildTargetEventKind,
  BuildTargetIdentifier,
  DidChangeBuildTarget
}
import org.eclipse.lsp4j.jsonrpc.Launcher

import scala.collection.JavaConverters._
import scala.collection.mutable
import scala.util.control.NonFatal

/**
 * A BSP server for a REPL session, listening on a Unix domain socket
 *
 * Accepts any number of clients, and notifies all of them when frames get created, removed,
 * or modified.
 *
 * Requires Java 16 or later. Use [[ReplBspServer.start]] to create one, and [[close]] to
 * stop it.
 *
 * @param socketPath the socket clients should connect to
 * @param absoluteSocketPath the absolute path of the socket file
 */
final class ReplBspServer private (
    val socketPath: Path,
    absoluteSocketPath: os.Path,
    serverChannel: ServerSocketChannel,
    session: ReplBspSession,
    log: String => Unit
) extends AutoCloseable {
  import ReplBspServer._

  private val pool: ExecutorService = Executors.newCachedThreadPool(threadFactory("ammonite-bsp"))

  private final class Connection(channel: SocketChannel) {
    @volatile var client: Option[BuildClient] = None
    @volatile var server: Option[ReplBuildServer] = None

    /*
     * Notifications are sent from a thread of their own for each client, in the order they're
     * triggered, so that clients slow to read them block neither the REPL (that triggers
     * them), nor the other clients. Clients that don't read them for too long get
     * disconnected.
     */
    private val notifier = {
      val executor = new ThreadPoolExecutor(
        1,
        1,
        30L,
        TimeUnit.SECONDS,
        new LinkedBlockingQueue[Runnable](maxPendingNotifications),
        threadFactory("ammonite-bsp-notify")
      )
      executor.allowCoreThreadTimeOut(true)
      executor
    }

    def notify(params: DidChangeBuildTarget): Unit =
      for {
        client0 <- client
        server0 <- server
        // only between the build/initialized notification and the build/shutdown request
        if server0.acceptsNotifications
      } {
        val task: Runnable = () =>
          try client0.onBuildTargetDidChange(params)
          catch {
            case NonFatal(e) =>
              log(s"Error notifying BSP client: $e")
          }
        try notifier.execute(task)
        catch {
          case _: RejectedExecutionException =>
            if (!notifier.isShutdown) {
              log("BSP client not reading notifications, closing its connection")
              close()
            }
        }
      }

    def close(): Unit = {
      notifier.shutdownNow()
      try channel.close()
      catch { case _: IOException => }
    }
  }
  private val connections = mutable.Set.empty[Connection]
  private val closed = new AtomicBoolean

  // the frames clients were last told about, guarded by announcedLock
  private val announcedLock = new Object
  private var announced = session.frames.map(session.targetId).toSet

  private val listener: FrameOutputs.Listener =
    new FrameOutputs.Listener {
      def frameCreated(frame: Frame): Unit = notifyClients(None)
      def frameChanged(frame: Frame): Unit = notifyClients(Some(frame))
    }
  session.outputs.addListener(listener)

  private def notifyClients(changed: Option[Frame]): Unit =
    announcedLock.synchronized {
      val current = session.frames.map(session.targetId).toSet
      def event(id: BuildTargetIdentifier, kind: BuildTargetEventKind) = {
        val ev = new BuildTargetEvent(id)
        ev.setKind(kind)
        ev
      }
      val created = (current -- announced).toSeq.map(event(_, BuildTargetEventKind.CREATED))
      val deleted = (announced -- current).toSeq.map(event(_, BuildTargetEventKind.DELETED))
      val changed0 = changed
        .map(session.targetId)
        .filter(id => current(id) && announced(id))
        .toSeq
        .map(event(_, BuildTargetEventKind.CHANGED))
      announced = current
      val events = created ++ deleted ++ changed0
      // queued while holding announcedLock, so that clients get events in order
      if (events.nonEmpty) {
        val params = new DidChangeBuildTarget(events.asJava)
        for (conn <- connections.synchronized(connections.toVector))
          conn.notify(params)
      }
    }

  private def serve(channel: SocketChannel): Unit = {
    val conn = new Connection(channel)
    val added = connections.synchronized {
      // checked while holding the lock, so that close() can't miss this connection
      !closed.get() && connections.add(conn)
    }
    if (!added) conn.close()
    else
      try {
        val server = new ReplBuildServer(session, () => conn.close(), pool)
        val launcher = new Launcher.Builder[BuildClient]()
          .setExecutorService(pool)
          // LSP4J reads message headers byte by byte
          .setInput(new BufferedInputStream(UnixDomainSockets.inputStream(channel)))
          .setOutput(UnixDomainSockets.outputStream(channel))
          .setRemoteInterface(classOf[BuildClient])
          .setLocalService(server)
          .create()
        conn.client = Some(launcher.getRemoteProxy)
        conn.server = Some(server)
        // returns when the connection gets closed, by the client or via build/exit
        launcher.startListening().get()
      } catch {
        case NonFatal(e) if !closed.get() =>
          log(s"BSP connection error: $e")
        case _: InterruptedException if closed.get() =>
      } finally {
        connections.synchronized(connections -= conn)
        conn.close()
      }
  }

  private val acceptThread: Thread = {
    val t = new Thread("ammonite-bsp-accept") {
      override def run(): Unit =
        try
          while (!closed.get()) {
            val channel = serverChannel.accept()
            try pool.execute(() => serve(channel))
            catch {
              case e: RejectedExecutionException =>
                // pool shut down, we're being closed
                try channel.close()
                catch { case _: IOException => }
                throw e
            }
          }
        catch {
          case NonFatal(e) if !closed.get() =>
            log(s"Error accepting BSP connections: $e")
          case NonFatal(_) => // closed
        }
    }
    t.setDaemon(true)
    t
  }

  /** Stops listening, closes all connections, and removes the socket file */
  def close(): Unit =
    if (closed.compareAndSet(false, true)) {
      session.outputs.removeListener(listener)
      try serverChannel.close()
      catch { case _: IOException => }
      connections.synchronized(connections.toVector).foreach(_.close())
      pool.shutdownNow()
      os.remove(absoluteSocketPath, checkExists = false)
    }
}

object ReplBspServer {

  /**
   * Starts a BSP server for `session`, listening on a Unix domain socket at `socketPath`
   *
   * Relative paths are relative to the current directory. They allow to work around the
   * maximum length of socket paths (about 100 characters).
   *
   * Fails if another process listens on `socketPath` already, or if something else than a
   * socket is there. A socket file left there by a process that isn't listening any more gets
   * removed.
   *
   * The socket file is only accessible to the current user, on POSIX systems.
   */
  def start(
      socketPath: String,
      session: ReplBspSession,
      log: String => Unit = System.err.println(_)
  ): ReplBspServer = {
    val socketPath0 = Paths.get(socketPath)
    val path = os.Path(socketPath0, os.pwd)
    if (os.exists(path, followLinks = false)) {
      val attributes = Files.readAttributes(
        path.toNIO,
        classOf[BasicFileAttributes],
        LinkOption.NOFOLLOW_LINKS
      )
      // Don't remove files or directories passed by mistake
      if (attributes.isRegularFile || attributes.isDirectory || attributes.isSymbolicLink)
        throw new IOException(s"Cannot create BSP socket $path: a file is there already")
      val inUse =
        try {
          UnixDomainSockets.connect(socketPath0).close()
          true
        } catch {
          case _: IOException => false
        }
      if (inUse)
        throw new IOException(s"Another process listens on BSP socket $path already")
      os.remove(path)
    }
    os.makeDir.all(path / os.up)
    val channel = UnixDomainSockets.listen(socketPath0)
    try {
      try Files.setPosixFilePermissions(path.toNIO, PosixFilePermissions.fromString("rw-------"))
      catch {
        case _: UnsupportedOperationException => // not a POSIX file system
      }
      val server = new ReplBspServer(socketPath0, path, channel, session, log)
      server.acceptThread.start()
      server
    } catch {
      case e: Throwable =>
        try channel.close()
        catch { case _: IOException => }
        os.remove(path, checkExists = false)
        throw e
    }
  }

  /**
   * Maximum number of notifications waiting to be sent to a client, before we consider it
   * stalled and close its connection
   */
  private def maxPendingNotifications = 1024

  private def threadFactory(name: String): ThreadFactory =
    new ThreadFactory {
      val count = new AtomicInteger
      def newThread(r: Runnable): Thread = {
        val t = new Thread(r, s"$name-${count.incrementAndGet()}")
        t.setDaemon(true)
        t
      }
    }
}
