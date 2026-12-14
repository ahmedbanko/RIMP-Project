package rimp

import org.scalacheck.{Gen, Shrink}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

import scala.collection.mutable

/**
 * Property-based tests: random RIMP programs are generated and the
 * reversibility guarantees of the interpreter are checked on each of them.
 */
class PropertyTest extends AnyFunSuite with ScalaCheckPropertyChecks {

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 300)

  // Shrinking a program's text would produce invalid programs, so it is disabled.
  implicit val noShrink: Shrink[String] = Shrink.shrinkAny

  private val vars = List("x", "y", "z")

  private def expr(depth: Int): Gen[String] =
    if (depth <= 0) Gen.oneOf(Gen.choose(-9, 9).map(_.toString), Gen.oneOf(vars).map("!" + _), Gen.choose(0, 2).map(k => s"a[$k]"))
    else Gen.frequency(
      2 -> expr(0),
      3 -> (for { l <- expr(depth - 1); o <- Gen.oneOf("+", "-", "*"); r <- expr(depth - 1) } yield s"($l $o $r)"))

  private val cond: Gen[String] = for {
    l <- expr(1); o <- Gen.oneOf("=", "!=", "<", ">", "<=", ">="); r <- expr(1)
    wrap <- Gen.oneOf(0, 1, 2)
    other <- Gen.oneOf("!x > 0", "!y = !z")
  } yield wrap match {
    case 0 => s"$l $o $r"
    case 1 => s"$l $o $r && $other"
    case _ => s"~($l $o $r) || $other"
  }

  // Each loop gets its own counter that the loop body does not modify, so every program terminates.
  private def stmt(depth: Int, loop: Int): Gen[String] = {
    val simple = Gen.oneOf(
      for { v <- Gen.oneOf(vars); e <- expr(2) } yield s"$v := $e",
      for { k <- Gen.choose(0, 2); e <- expr(2) } yield s"a[$k] := $e",
      for { k <- Gen.choose(0, 2) } yield s"a[a[$k] % 3 * (a[$k] % 3) % 3] := !x - 1",
      Gen.const("skip"))
    if (depth <= 0) simple
    else Gen.frequency(
      4 -> simple,
      1 -> (for { c <- cond; t <- block(depth - 1, loop * 10 + 1); e <- block(depth - 1, loop * 10 + 2) } yield s"if $c then $t else $e"),
      1 -> (for { n <- Gen.choose(0, 4); b <- stmts(depth - 1, loop * 10 + 3) } yield
        s"c$loop := $n; while !c$loop > 0 do { $b; c$loop := !c$loop - 1 }"))
  }

  private def stmts(depth: Int, loop: Int): Gen[String] =
    Gen.choose(1, 4).flatMap(n => Gen.sequence[List[String], String]((1 to n).map(j => stmt(depth, loop * 10 + j))).map(_.mkString("; ")))

  private def block(depth: Int, loop: Int): Gen[String] = stmts(depth, loop).map(s => s"{ $s }")

  private val program: Gen[String] = stmts(3, 1).map(body => s"x := 1; y := 2; z := 3; a := |3|; $body")

  private def restored(env: Map[String, Any]): Boolean = env.values.forall {
    case v: RVar => v.size == 1 && v.top.value == 0
    case s: mutable.Stack[_] => s.head.asInstanceOf[Array[RVar]].forall(e => e.size == 1 && e.top.value == 0)
    case _ => true
  }

  test("Running a program forward and then backward restores the initial state") {
    forAll(program) { code =>
      val i = new Interpreter
      val ast = i.parse(code)
      val env = i.eval(ast)
      assert(restored(i.eval(i.revAST(ast), env)), code)
    }
  }

  test("Reversing an AST twice gives back the original program") {
    forAll(program) { code =>
      val p = new Parser
      val ast = p.parse(code)
      assert(p.revAST(p.revAST(ast)).map(p.stmt2code) == ast.map(p.stmt2code), code)
    }
  }

  private val chain: Gen[(List[Int], List[String])] = for {
    n <- Gen.choose(1, 6)
    nums <- Gen.listOfN(n + 1, Gen.choose(1, 9))
    ops <- Gen.listOfN(n, Gen.oneOf("+", "-", "*"))
  } yield (nums, ops)

  // Reference result using the usual precedence and left-to-right grouping.
  private def reference(nums: List[Int], ops: List[String]): Int = {
    val terms = mutable.ListBuffer(nums.head)
    val signs = mutable.ListBuffer("+")
    nums.tail.zip(ops).foreach {
      case (n, "*") => terms(terms.length - 1) = terms.last * n
      case (n, o) => terms += n; signs += o
    }
    terms.zip(signs).map { case (t, s) => if (s == "-") -t else t }.sum
  }

  test("Arithmetic follows the usual precedence and left-to-right grouping") {
    forAll(chain) { case (nums, ops) =>
      val code = "r := " + nums.head + nums.tail.zip(ops).map { case (n, o) => s" $o $n" }.mkString
      val i = new Interpreter
      val env = i.eval(i.parse(code))
      assert(env("r").asInstanceOf[RVar].top.value == reference(nums, ops), code)
    }
  }
}
