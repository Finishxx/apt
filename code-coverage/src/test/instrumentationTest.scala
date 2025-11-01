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
      def parse(what: String): Source = source.parseAll(what).value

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

  "applyInstrumentation" - {
    "invalid" in {
      an[Any] should be thrownBy (applyInstrumentation(
        "",
        "",
        CodeLoc(1, 0)
      ))
      an[Any] should be thrownBy (applyInstrumentation(
        "",
        "",
        CodeLoc(0, 1)
      ))
      an[Any] should be thrownBy (applyInstrumentation(
        "",
        "",
        CodeLoc(1, 1)
      ))
    }
    "valid" - {
      "empty line" in {
        val test: String = "int hello(){}\n\n"
        val result: String = "int hello(){}\nhello;\n"
        applyInstrumentation("hello;", test, CodeLoc(1, 0)) should be(result)
      }
      "inside function" in {
        val test: String = "int hello(){}\n\n"
        val result: String = "int hello(){hello;}\n\n"

        applyInstrumentation("hello;", test, CodeLoc(0, 12)) should be(result)
      }
    }
  }

  "instrument" - {
    val fileId1: String = "main"
    val fileId2: String = "lib"
    val fileName1: String = "/" ++ fileId1 ++ ".c"
    val fileName2: String = "/" ++ fileId2 ++ ".c"
    val file1: os.Path = os.Path(fileName1)
    val file2: os.Path = os.Path(fileName2)

    def lineCounter(file: InstrumentedFile, line: Int): String =
      s"${file.mangled}[$line]++;"

    "instrumentFile" - {
      val parsed = parseFile(File(file1, testing.cFile1))
      "empty" in {
        instrumentFile(
          InstrumentedFile(parsed.path, parsed.content, parsed.source, List())
        ) should be("#include \"instrumentation.c\"\n" ++ parsed.content)
      }
      "one line function" in {
        val file = InstrumentedFile(
          parsed.path,
          parsed.content,
          parsed.source,
          List(CodeLoc(4, 13))
        )
        val result: String =
          """#include "instrumentation.c"
            |#include <stdio.h>
            |
            |int my_global = 45;
            |
            |int test() { instrument__main[4]++;return 0; }
            |int doubler(int x)
            |{
            |    int y = x + 1;
            |    for (int i = 0; i < 10; i++)
            |    {
            |        printf("%d\n", i);
            |    }
            |    return x * 2;
            |}
            |
            |int main(int argc, char **argv)
            |{
            |    printf("Hello %d", doubler(6));
            |    return 0;
            |}
            |""".stripMargin
        instrumentFile(file) should be(result)
      }
      "inside block" in {
        val file = InstrumentedFile(
          parsed.path,
          parsed.content,
          parsed.source,
          List(CodeLoc(10, 0))
        )
        val result: String =
          """#include "instrumentation.c"
            |#include <stdio.h>
            |
            |int my_global = 45;
            |
            |int test() { return 0; }
            |int doubler(int x)
            |{
            |    int y = x + 1;
            |    for (int i = 0; i < 10; i++)
            |    {
            |instrument__main[10]++;        printf("%d\n", i);
            |    }
            |    return x * 2;
            |}
            |
            |int main(int argc, char **argv)
            |{
            |    printf("Hello %d", doubler(6));
            |    return 0;
            |}
            |""".stripMargin
        instrumentFile(file) should be(result)
      }
      "in two functions" in {
        val file = InstrumentedFile(
          parsed.path,
          parsed.content,
          parsed.source,
          List(CodeLoc(4, 13), CodeLoc(10, 0))
        )
        val result: String =
          """#include "instrumentation.c"
            |#include <stdio.h>
            |
            |int my_global = 45;
            |
            |int test() { instrument__main[4]++;return 0; }
            |int doubler(int x)
            |{
            |    int y = x + 1;
            |    for (int i = 0; i < 10; i++)
            |    {
            |instrument__main[10]++;        printf("%d\n", i);
            |    }
            |    return x * 2;
            |}
            |
            |int main(int argc, char **argv)
            |{
            |    printf("Hello %d", doubler(6));
            |    return 0;
            |}
            |""".stripMargin
        instrumentFile(file) should be(result)
      }

    }

    "invalid" - {
      "empty" in {
        an[Any] should be thrownBy instrument(Nil)
      }
      "no main" in {
        an[Any] should be thrownBy instrument(List(file1 -> ""))
        an[Any] should be thrownBy instrument(List(file1 -> "a fun() {}"))
        an[Any] should be thrownBy instrument(
          List(file1 -> "asd fun() {}\nhello fin() {}")
        )
      }
      "main just declared" in {
        an[Any] should be thrownBy instrument(
          List(file1 -> "int main();")
        )
        an[Any] should be thrownBy instrument(
          List(file1 -> "int main();\nhello fin() {}")
        )
      }
      "multiple main definitions" in {
        an[Any] should be thrownBy instrument(
          List(file1 -> "int main() {}", file2 -> "int main() {}")
        )
      }
    }
    "main declared multiple times with one definition is fine" in {
      an[Any] should be thrownBy instrument(
        List(file1 -> "int main() {}", file2 -> "int main();")
      )
    }
    "file" - {
      // instrumentFile(InstrumentedFile)
    }

    "system" - {
      val test1: String = testing.cFile1
      val test2: String = testing.cFile2

      "empty main" ignore { // TODO: Finish later...
        instrument(List(file1 -> "int main() {}")) should be(
          List(file1 -> "int main() {main}")
        )
      }
      "test1" in {}

      "test2" in {}
    }
  }
