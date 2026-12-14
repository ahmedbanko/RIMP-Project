package rimp

import org.scalatest.funsuite.AnyFunSuite

class RegressionTest extends AnyFunSuite {

  private def run(code: String): (Interpreter, Map[String, Any]) = {
    val i = new Interpreter
    (i, i.eval(i.parse(code)))
  }

  private def top(env: Map[String, Any], x: String): Int = env(x).asInstanceOf[RVar].top.value

  private def assertRestored(i: Interpreter, env: Map[String, Any]): Unit = {
    env.foreach {
      case (name, v: RVar) => assert(v.size == 1 && v.top.value == 0, s"$name was not restored: $v")
      case (name, s: scala.collection.mutable.Stack[_]) =>
        val arr = s.head.asInstanceOf[Array[RVar]]
        assert(arr.forall(e => e.size == 1 && e.top.value == 0), s"$name was not restored")
      case _ =>
    }
  }

  private def forwardThenBackward(code: String): (Interpreter, Map[String, Any]) = {
    val i = new Interpreter
    val ast = i.parse(code)
    val env = i.eval(ast)
    (i, i.eval(i.revAST(ast), env))
  }

  test("Subtraction, division and modulo are left-associative") {
    val (_, env) = run("a := 10 - 3 - 2; b := 8 / 4 / 2; c := 2 * 3 % 4; d := 1 - 2 + 3")
    assert(top(env, "a") == 5)
    assert(top(env, "b") == 1)
    assert(top(env, "c") == 2)
    assert(top(env, "d") == 2)
  }

  test("Translated code keeps the meaning of grouped expressions") {
    val p = new Parser
    assert(p.translate("a := 10 - (3 - 2)") == "a := 10 - (3 - 2)")
    assert(p.translate("a := 10 - 3 - 2") == "a := 10 - 3 - 2")
    assert(p.translate("a := (1 + 2) * 3") == "a := (1 + 2) * 3")
  }

  test("Programs reverse correctly whatever the names of loop and branch variables") {
    val prog =
      """my_k := 3;
        |is_if := 0;
        |s := 0;
        |while !my_k > 0 do {
        |  s := !s + !my_k;
        |  if !is_if = 0 then is_if := 1 else is_if := 0;
        |  my_k := !my_k - 1
        |}""".stripMargin
    val (i, env) = forwardThenBackward(prog)
    assertRestored(i, env)
    val p = new Parser
    assert(p.invert(prog).startsWith("while-1 (!_k1 > 0) do"))
  }

  test("Array updates whose index reads the same array reverse correctly") {
    val (i, env) = forwardThenBackward("a := |4|; a[a[0]] := 3; a[a[0]] := 1")
    assertRestored(i, env)
    val (_, fwd) = run("a := |4|; a[a[0]] := 3; a[a[0]] := 1")
    val arr = fwd("a").asInstanceOf[scala.collection.mutable.Stack[Array[RVar]]].head
    assert(arr.map(_.top.value).toList == List(3, 0, 0, 1))
  }

  test("Long-running loops do not overflow the stack") {
    val prog = "i := 0; while !i < 200000 do i := !i + 1"
    val (i, env) = run(prog)
    assert(top(env, "i") == 200000)
    assert(env("i").toString.length > 0)
    val ast = i.parse(prog)
    val back = i.eval(i.revAST(ast), i.eval(ast))
    assertRestored(i, back)
  }

  test("Deeply nested parentheses parse quickly") {
    val p = new Parser
    val start = System.nanoTime()
    p.parse("x := " + "(" * 30 + "1" + ")" * 30)
    p.parse("if " + "(" * 15 + "!x > 0" + ")" * 15 + " then skip else skip")
    assert((System.nanoTime() - start) / 1e9 < 5)
  }

  test("Boolean conditions support && and ||") {
    val (_, env) = run("x := 3; if !x > 0 && !x < 5 then y := 1 else y := 2; if !x = 0 || ~(!x = 3) then z := 1 else z := 2")
    assert(top(env, "y") == 1)
    assert(top(env, "z") == 2)
  }

  test("If-statement ids above 9 are printed in full") {
    val p = new Parser
    val prog = (1 to 11).map(_ => "if 1 = 1 then skip else skip").mkString("; ")
    assert(p.translate(prog).contains("if-11 "))
  }
}
