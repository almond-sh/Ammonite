package ammonite.debugger

/**
 * Thrown (and caught) by [[Jdwp.ensureListening]] to initialize JDWP agents started with
 * `onthrow` (see [[Jdwp.javaOptions]]), that then start listening
 */
final class StartListening extends RuntimeException(null, null, false, false)
