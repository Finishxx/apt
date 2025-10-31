package instrumentation

import instrumentation.*
import ast.*
import parsing.*
import org.scalatest.*
import freespec.*
import matchers.*

class instrumentationTest extends AnyFreeSpec, should.Matchers, EitherValues:

  val zeroLoc: CodeLoc = CodeLoc(0, 0)
  val zeroSpan: Span = Span(zeroLoc, zeroLoc)
  val someSpan: Span = Span(CodeLoc(5, 5), CodeLoc(5, 5))
  val someSpanStart: CodeLoc = someSpan.start.copy(col = 0)
  def onLine(line: Int): CodeLoc = CodeLoc(line, 0)

  "sites" - {
    "comment" in {
      sites(Comment(zeroSpan, "asd")) shouldBe empty
    }
    "char" in {
      sites(CharacterLiteral(zeroSpan, 'a')) shouldBe empty
    }
    "string" in {
      sites(StringLiteral(zeroSpan, "asd")) shouldBe empty
    }
    "basic statement" in {
      sites(BasicStatement(someSpan, "asd;")) should be(List(someSpanStart))
    }
    "block" in {
      def parse(what: String): Block =
        blockStatement.parseAll(what).value

      val test1 = "{\n}"
      sites(parse(test1)) shouldBe empty

      val test2 = "{asd;}"
      sites(parse(test2)) should be(List(onLine(0)))

      val test3 = "{asd; asd;}"
      sites(parse(test3)) should be(List(onLine(0)))

      val test4 =
        """{{   asd; }
          |    {   asd;   }}""".stripMargin
      sites(parse(test4)) should be(
        List(onLine(0), CodeLoc(1, 0))
      )
    }
    "while statement" in {
      def parse(what: String): WhileStatement =
        whileStatement.parseAll(what).value

      val test1 = "while () {}"
      sites(parse(test1)) should be(List(onLine(0)))

      val test2 = "while () {\nasd;}"
      sites(parse(test2)) should be(List(onLine(0), onLine(1)))

      val test3 = "while () {\n\nasd;\nasd;\n{}asd;}"
      sites(parse(test3)) should be(
        List(onLine(0), onLine(2), onLine(3), onLine(4))
      )

    }
    "if statement" in {
      def parse(what: String): IfStatement = ifStatement.parseAll(what).value

      val test1 = "if () {}"
      sites(parse(test1)) should be(List(onLine(0)))

      val test2 = "if () {asd;}"
      sites(parse(test2)) should be(List(onLine(0)))

      val test3 = "if () {\nasd; asd; \n \n asd;}"
      sites(parse(test3)) should be(List(onLine(0), onLine(1), onLine(3)))
    }
    "for statement" in {
      def parse(what: String): ForStatement = forStatement.parseAll(what).value

      val test1 = "for () {}"
      sites(parse(test1)) should be(List(onLine(0)))

      val test2 = "for () {asd;}"
      sites(parse(test2)) should be(List(onLine(0)))

      val test3 = "for () {\nasd; asd; \n \n asd;}"
      sites(parse(test3)) should be(List(onLine(0), onLine(1), onLine(3)))
    }
    "function" - {
      def parse(what: String): FunctionDefinition =
        functionDefinition.parseAll(what).value
      "multi line" in {
        val test1 =
          """a fun() {
            |}""".stripMargin
        sites(parse(test1)) should be(List(CodeLoc(0, 9)))

        val test2 =
          """a fun() {
            | asd;}""".stripMargin
        sites(parse(test2)) should be(List(onLine(1)))
      }
      "one line" in {
        val test1 = "a fun() {  asd;}"
        sites(parse(test1)) should be(List(CodeLoc(0, 9)))

        val test2 = "a fun() {}"
        sites(parse(test2)) should be(List(CodeLoc(0, 9)))
      }
    }

    "source" in {
      def parse(what: String): Source = file.parseAll(what).value

      val test1 = ""
      sites(parse(test1)) shouldBe empty

      val test2 = "#include \"ads.h\""
      sites(parse(test2)) shouldBe empty

      val test3 =
        """#include "hello.h"
          |int a = 0;
          |a fun() {}""".stripMargin
      sites(parse(test3)) should be(List(CodeLoc(2, 9)))

      val test4 =
        """#include "hello.h"
          |int a = 0;
          |a fun() { asd;}""".stripMargin
      sites(parse(test4)) should be(List(CodeLoc(2, 9)))

      val test5 =
        """#include "hello.h"
          |int a = 0;
          |a fun() {
          |asd;}""".stripMargin
      sites(parse(test5)) should be(List(CodeLoc(3, 0)))
    }
  }

  "describeFile" - {

  }

  "instrument" - {
    "invalid" in {}
  }
