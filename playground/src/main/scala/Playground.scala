import rimp.{Interpreter, RVar}

import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.annotation.{JSExport, JSExportTopLevel}

/**
 * Entry point of the web playground. Runs a RIMP program forward and then
 * backward, recording the state of every variable after each step.
 */
@JSExportTopLevel("RIMP")
object Playground {

  private class StepLimitReached extends Exception

  // Number of most recent values shown for each variable's history stack.
  private val historyShown = 12

  /**
   * Runs the given program and returns the recorded execution as a JavaScript object.
   *
   * @param code     The RIMP source code.
   * @param maxSteps The maximum number of steps to run before stopping.
   */
  @JSExport
  def run(code: String, maxSteps: Int): js.Dynamic = {
    val i = new Interpreter
    val steps = js.Array[js.Dynamic]()
    var forwardSteps = 0

    def isHidden(name: String) = name.startsWith("_")

    def snapshot(phase: String, stmt: String, env: Map[String, Any]): js.Dynamic = {
      val names = env.keys.toList.sortBy(n => (isHidden(n), n))
      val vars = js.Array[js.Dynamic]()
      names.foreach { name =>
        env(name) match {
          case v: RVar =>
            val history = v.history
            vars.push(js.Dynamic.literal(
              name = name, hidden = isHidden(name), kind = "int",
              value = v.top.value.toString,
              depth = history.length - 1,
              stack = js.Array(history.take(historyShown): _*)))
          case s: mutable.Stack[_] =>
            val arr = s.head.asInstanceOf[Array[RVar]]
            vars.push(js.Dynamic.literal(
              name = name, hidden = isHidden(name), kind = "array",
              value = arr.map(_.top.value).mkString("[", ", ", "]"),
              cells = js.Array(arr.map(_.top.value): _*),
              depth = s.size - 1))
          case _ =>
        }
      }
      js.Dynamic.literal(phase = phase, stmt = stmt, vars = vars)
    }

    var phase = "forward"
    i.stepListener = (s, env) => {
      if (steps.length > maxSteps) throw new StepLimitReached
      steps.push(snapshot(phase, i.stmt2code(s), env))
    }

    def result(error: String, translated: String, inverted: String): js.Dynamic =
      js.Dynamic.literal(
        error = error, translated = translated, inverted = inverted,
        steps = steps, forwardSteps = forwardSteps)

    val ast =
      try i.parse(code)
      catch {
        case e: Exception if e.getMessage == "lexing error" =>
          return result("Syntax error: the program contains characters or symbols RIMP does not recognise.", "", "")
        case _: Exception =>
          return result("Syntax error: the program is not formed correctly.", "", "")
      }
    val translated = i.translate(code)
    val inverted = i.invert(code)

    try {
      steps.push(snapshot("start", "", Map()))
      val env = i.eval(ast)
      forwardSteps = steps.length - 1
      phase = "backward"
      i.eval(i.revAST(ast), env)
      result(null, translated, inverted)
    } catch {
      case _: StepLimitReached =>
        result(s"Stopped after $maxSteps steps. The program may not terminate.", translated, inverted)
      case e: NoSuchElementException if e.getMessage != null && e.getMessage.startsWith("key not found: ") =>
        result(s"Runtime error: '${e.getMessage.stripPrefix("key not found: ")}' is read before it is assigned.", translated, inverted)
      case _: ArrayIndexOutOfBoundsException =>
        result("Runtime error: array index out of bounds.", translated, inverted)
      case e: ArithmeticException =>
        result(s"Runtime error: ${e.getMessage}.", translated, inverted)
      case e: Throwable =>
        result(s"Runtime error: ${e.getMessage}", translated, inverted)
    }
  }
}
