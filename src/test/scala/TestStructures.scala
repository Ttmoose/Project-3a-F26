package edu.luc.cs.laufer.cs371.expressions

import java.io.ByteArrayOutputStream
import org.scalatest.funsuite.AnyFunSuite
import Expr.*
import Value.*
import behaviors.*

class TestStructures extends AnyFunSuite:

  private def parse(input: String): Expr =
    val result = ASTBuilder.parseAll(ASTBuilder.repl, input)
    assert(result.successful, s"Failed to parse '$input': $result")
    result.get

  test("structure creation and chained selection produce the expected AST") {
    val actual = parse("r = { a: 3 + 4, nested: { b: 9 } }; r.nested.b;")
    val expected = Block(List(
      Assign(
        List("r"),
        Struct(Map(
          "a" -> Plus(Constant(3), Constant(4)),
          "nested" -> Struct(Map("b" -> Constant(9)))
        ))
      ),
      Select(Select(Variable("r"), "nested"), "b")
    ))

    assert(actual == expected)
    assert(parse("r.nested.b = 10;") == Block(List(
      Assign(List("r", "nested", "b"), Constant(10))
    )))
  }

  test("structures evaluate their fields and support field selection") {
    val store = emptyStore()
    val program = parse("r = { a: 3 + 4, nested: { b: 9 } }; r.a + r.nested.b;")

    assert(evaluate(store)(program).get == Num(16))
    val r = store("r").asInstanceOf[Ins]
    assert(r.fields("a") == Num(7))
    assert(r.fields("nested").asInstanceOf[Ins].fields("b") == Num(9))
  }

  test("field assignment updates existing fields and adds new fields") {
    val store = emptyStore()
    val program = parse("r = { a: 1 }; r.a = 2; r.b = r.a + 3; r.b;")

    assert(evaluate(store)(program).get == Num(5))
    val fields = store("r").asInstanceOf[Ins].fields
    assert(fields("a") == Num(2))
    assert(fields("b") == Num(5))
  }

  test("structure assignment preserves JavaScript-style object aliases") {
    val store = emptyStore()
    val program = parse("first = { score: 25 }; second = first; second.score = 35; first.score;")

    assert(evaluate(store)(program).get == Num(35))
    assert(store("first").asInstanceOf[Ins].fields eq store("second").asInstanceOf[Ins].fields)
  }

  test("the linked-list example sums all nodes") {
    val store = emptyStore()
    val program = parse(
      "l = { head: 1, tail: { head: 2, tail: { head: 3, tail: 0 } } }; " +
        "sum = 0; curr = l; " +
        "while (curr) { sum = sum + curr.head; curr = curr.tail; } sum;"
    )

    assert(evaluate(store)(program).get == Num(6))
    assert(store("sum") == Num(6))
    assert(store("curr") == Num(0))
  }

  test("invalid field operations become evaluation failures") {
    val missing = evaluate(emptyStore())(parse("r = {}; r.missing;"))
    assert(missing.isFailure)
    assert(missing.failed.get.isInstanceOf[NoSuchFieldException])

    val selectNumber = evaluate(emptyStore())(parse("x = 1; x.field;"))
    assert(selectNumber.isFailure)
    assert(selectNumber.failed.get.isInstanceOf[IllegalArgumentException])

    val assignNumber = evaluate(emptyStore())(parse("x = 1; x.field = 2;"))
    assert(assignNumber.isFailure)
    assert(assignNumber.failed.get.isInstanceOf[IllegalArgumentException])
  }

  test("structures and selections survive unparser round trips and JSON conversion") {
    val original = parse("r = { a: 1, nested: { b: 2 } }; r.nested.b = r.a + 4;")
    val reparsed = parse(toUnparsed(original))

    assert(reparsed == Block(List(original)))
    val json = toJson(original).toString
    assert(json.contains("Struct"))
    assert(json.contains("Select"))
  }

  test("the REPL retains and displays structures between entries") {
    val store = emptyStore()
    val output = new ByteArrayOutputStream()

    Console.withOut(output):
      Calculator.process("r = { a: 4 };", store)
      Calculator.process("r.b = r.a + 2;", store)
      Calculator.process("r.b;", store)

    val text = output.toString
    assert(text.contains("It evaluates to Success(Num(6))"))
    assert(text.contains("r -> Ins(Map(a -> Num(4), b -> Num(6)))"))
    assert(store("r").asInstanceOf[Ins].fields("b") == Num(6))
  }

end TestStructures
