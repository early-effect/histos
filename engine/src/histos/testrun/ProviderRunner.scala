package histos.testrun

import histos.pack.MainClass
import histos.workspace.{IoFailure, IoFault, ManagedRoots}

import java.nio.file.{Files, Path}

import zio.{Scope, ZIO}

/** What one child runs. It stays a value until spawn copies it into that process. */
final case class ProviderNote(
    framework: String,
    inventory: Path,
    patterns: List[SuitePattern],
    filter: TestFilter = TestFilter.empty,
):
  def environment: Map[String, String] =
    val indexed = patterns.zipWithIndex.map: (pattern, index) =>
      s"${ProviderRunner.PatternPrefix}$index" -> pattern.value
    Map(
      ProviderRunner.Framework    -> framework,
      ProviderRunner.Inventory    -> inventory.toAbsolutePath.toString,
      ProviderRunner.PatternCount -> patterns.length.toString,
    ) ++ indexed ++ TestFilter.environment(filter)

/** The child that loads an sbt `Framework`. The engine does not. */
object ProviderRunner:
  private[testrun] val Framework: String     = "HISTOS_FRAMEWORK"
  private[testrun] val Inventory: String     = "HISTOS_SUITE_INVENTORY"
  private[testrun] val PatternCount: String  = "HISTOS_PATTERN_COUNT"
  private[testrun] val PatternPrefix: String = "HISTOS_PATTERN_"
  val Main: MainClass                        = MainClass.trusted("subprocess.Provider")
  val Worker: MainClass                      = MainClass.trusted("subprocess.Worker")
  val Done: String                           = "HISTOS_DONE"

  /** The child uses this status when the framework discovers nothing. It is not `no tests`. */
  val NoneFound: Int = 2

  /** Suites were discovered, and none of them matched the pattern. */
  val NoneMatched: Int = 3

  /** The framework finished without emitting an sbt `Status.Success` event. */
  private[histos] val NonePassed: Int = 4

  /** The child receives a file of binary names instead of authority to enumerate its classpath. */
  def inventory(classes: Path): ZIO[Scope, IoFailure, Path] =
    for
      lease <- ZIO.acquireRelease(ManagedRoots.temporaryDirectory("histos-test-inventory"))(_.deleteTree.ignore)
      out = lease.path.resolve("suites.txt")
      directory <- ManagedRoots.directoryIO(ManagedRoots.Origin.BuildProducts, classes)
      entries   <- directory.walk()
      names = entries
        .collect {
          case entry if entry.attributes.isRegularFile && entry.path.getFileName.toString.endsWith(".class") =>
            classes.relativize(entry.path).toString.stripSuffix(".class").replace('\\', '.').replace('/', '.')
        }
        .filter(name => name.nonEmpty && !name.contains("$$"))
        .sorted
      _ <- ZIO
        .attemptBlocking(Files.writeString(out, names.mkString("\n")))
        .mapError(_ => IoFailure(out, IoFault.Write))
    yield out

  /** One request file the resident worker reads. The one-shot child still uses the environment. */
  def request(token: String, note: ProviderNote): String =
    val env   = note.environment
    val lines =
      List(token, note.framework, note.inventory.toAbsolutePath.toString, note.patterns.length.toString) ++
        note.patterns.map(_.value) ++
        List(env.getOrElse(TestFilter.ArgCount, "0")) ++
        note.filter.argv
    lines.mkString("\n") + "\n"

  /** Stable source. The framework, suite inventory, and patterns arrive in the child's environment. */
  def source: String =
    s"""package subprocess
       |
       |import sbt.testing._
       |
       |import java.util.concurrent.atomic.AtomicBoolean
       |
       |object Worker {
       |  def main(args: Array[String]): Unit = {
       |    val reader = new java.io.BufferedReader(new java.io.InputStreamReader(System.in, java.nio.charset.StandardCharsets.UTF_8))
       |    var line = reader.readLine()
       |    while (line != null) {
       |      val request = java.nio.file.Files.readAllLines(java.nio.file.Path.of(line), java.nio.charset.StandardCharsets.UTF_8)
       |      val token = request.get(0)
       |      val code = Provider.run(request)
       |      System.out.println("${Done} " + token + " " + code)
       |      System.out.flush()
       |      line = reader.readLine()
       |    }
       |  }
       |}
       |
       |object Provider {
       |  def main(args: Array[String]): Unit = {
       |    System.exit(runEnv())
       |  }
       |
       |  def run(request: java.util.List[String]): Int = {
       |    val frameworkName = request.get(1)
       |    val inventory = java.nio.file.Path.of(request.get(2))
       |    val patternCount = Integer.parseInt(request.get(3))
       |    val patterns = new Array[String](patternCount)
       |    var i = 0
       |    while (i < patternCount) {
       |      patterns(i) = compiled(request.get(4 + i))
       |      i += 1
       |    }
       |    val argAt = 4 + patternCount
       |    val argCount = Integer.parseInt(request.get(argAt))
       |    val runnerArgs = new Array[String](argCount)
       |    i = 0
       |    while (i < argCount) {
       |      runnerArgs(i) = request.get(argAt + 1 + i)
       |      i += 1
       |    }
       |    runOnce(frameworkName, inventory, patterns, runnerArgs)
       |  }
       |
       |  def runEnv(): Int = {
       |    runOnce(getenv("${Framework}"), java.nio.file.Path.of(getenv("${Inventory}")), suitePatterns, runnerArgs)
       |  }
       |
       |  def runOnce(frameworkName: String, inventory: java.nio.file.Path, patterns: Array[String], args: Array[String]): Int = {
       |    val names = java.nio.file.Files.readString(inventory).linesIterator.toList
       |    val loader = getClass.getClassLoader
       |    val raw = Class.forName(frameworkName, true, loader).getDeclaredConstructor().newInstance()
       |    val framework = classOf[Framework].cast(raw)
       |    val discovered = discover(names, framework.fingerprints, loader).filter(task => suiteAllowed(task.fullyQualifiedName(), patterns))
       |    if (discovered.isEmpty) if (patterns.length == 0) $NoneFound else $NoneMatched
       |    else {
       |      val runner = framework.runner(args, Array.empty[String], loader)
       |      val failed = new AtomicBoolean(false)
       |      val passed = new AtomicBoolean(false)
       |      run(runner.tasks(discovered.toArray), handler(failed, passed))
       |      val summary = runner.done()
       |      if (summary != null && summary.nonEmpty) println(summary)
       |      if (failed.get) 1 else if (passed.get) 0 else $NonePassed
       |    }
       |  }
       |
       |  private def run(tasks: Array[Task], events: EventHandler): Unit =
       |    tasks.foreach { task =>
       |      val more = task.execute(events, Array(console))
       |      if (more != null && more.nonEmpty) run(more, events)
       |    }
       |
       |  private def handler(failed: AtomicBoolean, passed: AtomicBoolean): EventHandler = new EventHandler {
       |    def handle(event: Event): Unit =
       |      event.status match {
       |        case Status.Failure | Status.Error | Status.Canceled => failed.set(true)
       |        case Status.Success                                  => passed.set(true)
       |        case _                                               => ()
       |      }
       |  }
       |
       |  private val console: Logger = new Logger {
       |    def ansiCodesSupported(): Boolean = false
       |    def error(message: String): Unit = System.err.println(message)
       |    def warn(message: String): Unit = System.err.println(message)
       |    def info(message: String): Unit = System.out.println(message)
       |    def debug(message: String): Unit = System.out.println(message)
       |    def trace(thrown: Throwable): Unit = thrown.printStackTrace(System.err)
       |  }
       |
       |  private def getenv(name: String): String = {
       |    val value = System.getenv(name)
       |    if (value == null) "" else value
       |  }
       |
       |  private val runnerArgs: Array[String] = {
       |    val countText = getenv("${TestFilter.ArgCount}")
       |    val count = if (countText.isEmpty) 0 else Integer.parseInt(countText)
       |    val found = new Array[String](count)
       |    var i = 0
       |    while (i < count) {
       |      found(i) = getenv("${TestFilter.ArgPrefix}" + i)
       |      i += 1
       |    }
       |    found
       |  }
       |
       |  private val suitePatterns: Array[String] = {
       |    val countText = getenv("${PatternCount}")
       |    val count = if (countText.isEmpty) 0 else Integer.parseInt(countText)
       |    val found = new Array[String](count)
       |    var i = 0
       |    while (i < count) {
       |      found(i) = getenv("${PatternPrefix}" + i)
       |      i += 1
       |    }
       |    found.map(pattern => compiled(pattern))
       |  }
       |
       |  private def compiled(pattern: String): String = {
       |    val body = pattern.flatMap {
       |      case '*' => ".*"
       |      case '?' => "."
       |      case c if "\\\\.+()[]{}^$$|".contains(c) => "\\\\" + c
       |      case c => c.toString
       |    }
       |    "^" + body + "$$"
       |  }
       |
       |  private def suiteAllowed(name: String, patterns: Array[String]): Boolean = {
       |    val shown = if (name.endsWith("$$") && !name.endsWith("$$$$")) name.substring(0, name.length - 1) else name
       |    if (patterns.length == 0) true
       |    else patterns.exists(pattern => shown.matches(pattern) || name.matches(pattern))
       |  }
       |
       |  private def discover(names: List[String], fingerprints: Array[Fingerprint], loader: ClassLoader): List[TaskDef] = {
       |    fingerprints.toList.flatMap {
       |      case finger: SubclassFingerprint =>
       |        names.flatMap(name => matched(name, finger.isModule, finger.superclassName, loader).map { _ =>
       |          new TaskDef(name, finger, false, Array(new SuiteSelector))
       |        })
       |      case finger: AnnotatedFingerprint =>
       |        names.flatMap { name =>
       |          val runtime = if (finger.isModule) name + "$$" else name
       |          loaded(runtime, loader).filter(hasAnnotation(_, finger.annotationName, loader)).map { _ =>
       |            new TaskDef(name, finger, false, Array(new SuiteSelector))
       |          }
       |        }
       |      case _ => Nil
       |    }
       |  }
       |
       |  private def matched(name: String, module: Boolean, superclass: String, loader: ClassLoader): Option[Class[?]] =
       |    loaded(if (module) name + "$$" else name, loader).filter { cls =>
       |      loaded(superclass, loader).exists(parent => parent.isAssignableFrom(cls) && (cls != parent))
       |    }
       |
       |  private def hasAnnotation(cls: Class[?], annotation: String, loader: ClassLoader): Boolean =
       |    loaded(annotation, loader).exists(mark => cls.getAnnotations.exists(found => mark.isInstance(found)))
       |
       |  private def loaded(name: String, loader: ClassLoader): Option[Class[?]] =
       |    try Some(Class.forName(name, false, loader))
       |    catch { case _: ClassNotFoundException | _: NoClassDefFoundError => None }
       |}
       |""".stripMargin

  def note(framework: String, classes: Path, patterns: List[SuitePattern]): String =
    (framework :: classes.toAbsolutePath.toString :: patterns.map(_.value)).mkString("\n") + "\n"
end ProviderRunner
