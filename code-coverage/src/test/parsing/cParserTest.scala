package parsing

import ast.*
import org.scalatest.*
import freespec.*
import matchers.*

class cParserTest extends AnyFreeSpec, should.Matchers, EitherValues:

  "whitespace" - {
    "comments" - {
      "line" in {
        lineComment.parseAll("").isLeft should be(true)
        lineComment.parseAll("/").isLeft should be(true)
        lineComment.parseAll("/a/").isLeft should be(true)
        lineComment.parseAll("/\n/").isLeft should be(true)

        lineComment.parseAll("//").value should be("")
        lineComment.parseAll("//a").value should be("a")
        lineComment.parseAll("////a").value should be("//a")
        lineComment.parseAll("//*//a").value should be("*//a")

        lineComment.parseAll("//\n").value should be("")
        lineComment.parseAll("//\n\n").isLeft should be(true)
      }
      "block" in {
        blockComment.parseAll("").isLeft should be(true)
        blockComment.parseAll("/").isLeft should be(true)
        blockComment.parseAll("//").isLeft should be(true)
        blockComment.parseAll("/*").isLeft should be(true)
        blockComment.parseAll("/**").isLeft should be(true)

        blockComment.parseAll("/**/").value should be("")
        blockComment.parseAll("/*a*/").value should be("a")
        blockComment.parseAll("/*\n*/").value should be("\n")
        blockComment.parseAll("/*\na\n*/").value should be("\na\n")
      }
    }
    "newlines" - {
      newLine.parseAll("\n").isRight should be(true)
      newLine.parseAll("\r\n").isRight should be(true)
      newLine.parseAll("").isRight should be(true)
      newLine.parseAll("a").isLeft should be(true)

    }
  }

  "literals" - {
    "character" in {
      characterLiteral.parseAll("").isLeft should be(true)
      characterLiteral.parseAll("'").isLeft should be(true)
      characterLiteral.parseAll("''").isLeft should be(true)
      characterLiteral.parseAll("'a '").isLeft should be(true)
      characterLiteral.parseAll("'  '").isLeft should be(true)

      characterLiteral.parseAll("'\n'").value.value should be('\n')
      characterLiteral.parseAll("' '").value.value should be(' ')
      characterLiteral.parseAll("'@'").value.value should be('@')
      characterLiteral.parseAll("'a'").value.value should be('a')
      characterLiteral.parseAll("'2'").value.value should be('2')
    }
    "string" in {
      stringLiteral.parseAll("").isLeft should be(true)
      stringLiteral.parseAll("\"").isLeft should be(true)
      stringLiteral.parseAll("\" asdasdasd").isLeft should be(true)
      stringLiteral.parseAll("asdasdasd\"").isLeft should be(true)

      stringLiteral.parseAll("\"\"").value.value.length should be(0)
      stringLiteral.parseAll("\"asd\"").value.value should be("asd")
      stringLiteral.parseAll("\"asd\n\"").value.value should be("asd\n")
    }
  }

  "statements" - {
    "basic" in {
      basicStatement.parseAll("").isLeft should be(true)
      basicStatement.parseAll("a").isLeft should be(true)
      basicStatement.parseAll("asdasdas").isLeft should be(true)
      basicStatement.parseAll("a \n   \t").isLeft should be(true)
      basicStatement.parseAll(";;").isLeft should be(true)

      basicStatement.parseAll(";").value.value should be(";")
      basicStatement.parseAll("a;").value.value should be("a;")
      basicStatement.parseAll("a \n   \t;").value.value should be("a \n   \t;")
      basicStatement.parseAll("a \n {}\t;").value.value should be("a \n {}\t;")
    }

    "if" in {
      ifStatement.parseAll("").isLeft should be(true)
      ifStatement.parseAll("if").isLeft should be(true)
      ifStatement.parseAll("if ()").isLeft should be(true)
      ifStatement.parseAll("if (\")\" {}").isLeft should be(true)
      ifStatement.parseAll("if () {\"}\"").isLeft should be(true)
      ifStatement.parseAll("if () {").isLeft should be(true)
      ifStatement.parseAll("if(){}else").isLeft should be(true)
      ifStatement.parseAll("if(){}else{").isLeft should be(true)

      ifStatement.parseAll("if() {}").value.`else` should be(None)
      ifStatement.parseAll("if(){}").value.`else` should be(None)
      ifStatement.parseAll("if(){}else{}").value.`else` should matchPattern {
        case Some(ast.Block(_, List())) =>
      }
      ifStatement.parseAll("if\n()\n\n\t{}").value.`else` should be(None)
      ifStatement.parseAll("if(){\"}{\";}else{}").value should matchPattern {
        case ast.IfStatement(
              _,
              ast.Block(_, List(BasicStatement(_, "\"}{\";"))),
              Some(ast.Block(_, List()))
            ) =>
      }

    }
    "block" in {
      blockStatement.parseAll("").isLeft should be(true)
      blockStatement.parseAll("{").isLeft should be(true)
      blockStatement.parseAll("}").isLeft should be(true)
      blockStatement.parseAll("{ int a = 0;").isLeft should be(true)
      blockStatement.parseAll("{ int a = '}';").isLeft should be(true)

      val oneSimple =
        blockStatement.parseAll("{ int a = '}';}").value.statements
      oneSimple should have size 1
      oneSimple.head should matchPattern {
        case BasicStatement(_, "int a = '}';") =>
      }

      blockStatement.parseAll("{}").value.statements should be(Nil)
      blockStatement.parseAll("{{}}").value.statements should matchPattern {
        case List(ast.Block(_, List())) =>
      }

      blockStatement
        .parseAll("{\n{\n}\n}")
        .value
        .statements should matchPattern { case List(ast.Block(_, List())) =>
      }

      blockStatement
        .parseAll("{\nasd;\n{\nasd;\n}\nasd;\n}")
        .value
        .statements should matchPattern {
        case List(
              BasicStatement(_, "asd;"),
              ast.Block(_, List(BasicStatement(_, "asd;"))),
              BasicStatement(_, "asd;")
            ) =>
      }
    }
    "while" in {
      whileStatement.parseAll("").isLeft should be(true)
      whileStatement.parseAll("while").isLeft should be(true)
      whileStatement.parseAll("while (").isLeft should be(true)
      whileStatement.parseAll("while ()").isLeft should be(true)
      whileStatement.parseAll("while (\")\" {}").isLeft should be(true)
      whileStatement.parseAll("while () {").isLeft should be(true)
      whileStatement.parseAll("while {\"}\"").isLeft should be(true)

      whileStatement.parseAll("while () {}").isRight should be(true)
      whileStatement.parseAll("while (asd) {}").isRight should be(true)
      whileStatement.parseAll("while (\")\") {}").isRight should be(true)
      whileStatement.parseAll("while (\')\') {}").isRight should be(true)
      whileStatement.parseAll("while () {\"}\";}").isRight should be(true)
      whileStatement.parseAll("while () {\'}\';}").isRight should be(true)
    }
    "for" in {
      forStatement.parseAll("").isLeft should be(true)
      forStatement.parseAll("for").isLeft should be(true)
      forStatement.parseAll("for (").isLeft should be(true)
      forStatement.parseAll("for ()").isLeft should be(true)
      forStatement.parseAll("for (\")\" {}").isLeft should be(true)
      forStatement.parseAll("for () {").isLeft should be(true)
      forStatement.parseAll("for {\"}\"").isLeft should be(true)

      forStatement.parseAll("for () {}").isRight should be(true)
      forStatement.parseAll("for (asd) {}").isRight should be(true)
      forStatement.parseAll("for (\")\") {}").isRight should be(true)
      forStatement.parseAll("for (\')\') {}").isRight should be(true)
      forStatement.parseAll("for () {\"}\";}").isRight should be(true)
      forStatement.parseAll("for () {\'}\';}").isRight should be(true)
    }
  }

  "functions" - {
    "invalid" in {
      functionDefinition.parseAll("").isLeft should be(true)
      functionDefinition.parseAll("a f").isLeft should be(true)
      functionDefinition.parseAll("a f(").isLeft should be(true)
      functionDefinition.parseAll("a f()").isLeft should be(true)
      functionDefinition.parseAll("a f() {").isLeft should be(true)
      functionDefinition.parseAll("f() {}").isLeft should be(true)
      functionDefinition.parseAll("f();").isLeft should be(true)
    }
    "declaration" in {
      functionDefinition.parseAll("a f();").isRight should be(true)
      functionDefinition.parseAll("a f(asd\n);").isRight should be(true)
      functionDefinition.parseAll("a \nf(\n);").isRight should be(true)
      functionDefinition.parseAll("a f(\")\");").isRight should be(true)
      functionDefinition.parseAll("a f(\')\');").isRight should be(true)
    }
    "definition" in {
      functionDefinition.parseAll("a f() {}").isRight should be(true)
      functionDefinition.parseAll("a f(asdasd;\n) {}").isRight should be(true)
      functionDefinition
        .parseAll("a f(asdasd;\n;)\n{\nasdasd;\n;}")
        .isRight should be(true)
      functionDefinition.parseAll("a f(\")\") {\"}\";}").isRight should be(true)
      functionDefinition.parseAll("a f(\')\') {\'}\';}").isRight should be(true)
    }
  }

  "includes" - {
    "incorrect" in {
      parsing.include.parseAll("").isLeft should be(true)
      parsing.include.parseAll("a").isLeft should be(true)
      parsing.include.parseAll("#").isLeft should be(true)
      parsing.include.parseAll("#ynclude \"a.h\"").isLeft should be(true)
      parsing.include.parseAll("#include (a.h)").isLeft should be(true)
      parsing.include.parseAll("#include").isLeft should be(true)
      parsing.include.parseAll("#include\"a.h\"").isLeft should be(true)
      parsing.include.parseAll("#include\n\"a.h\"").isLeft should be(true)
      parsing.include.parseAll("#include\r\n\"a.h\"").isLeft should be(true)
      parsing.include.parseAll("#include<a.h>").isLeft should be(true)
    }
    "file" in {
      parsing.include.parseAll("#include \"a.h\"").value should matchPattern {
        case ast.FileInclude(_, "a.h") =>
      }
      parsing.include.parseAll("#include \"a\"").value should matchPattern {
        case ast.FileInclude(_, "a") =>
      }
    }
    "library" in {
      parsing.include.parseAll("#include <a.h>").value should matchPattern {
        case ast.LibraryInclude(_, "a.h") =>
      }
      parsing.include.parseAll("#include <a>").value should matchPattern {
        case ast.LibraryInclude(_, "a") =>
      }
    }
  }

  "programs" - {
    "invalid" in {
      file.parseAll("asd").isLeft should be(true)
      file.parseAll("#include").isLeft should be(true)
      file.parseAll("#include <\"").isLeft should be(true)
      file.parseAll("a f() {").isLeft should be(true)
      file.parseAll("a f() {} a g() {").isLeft should be(true)
    }

    "simple" in {
      file.parseAll("").isRight should be(true)
      file.parseAll("\na \nf()\n {}\n").isRight should be(true)
      file.parseAll("a f(){}").isRight should be(true)
      file.parseAll("#include \"hello\"a f() {}").isRight should be(true)
      file
        .parseAll("#include \"hello\"a f() {asd; {}}a g() {}")
        .isRight should be(true)
    }

    "test1.c" in {
      val test: String = """#include <stdio.h>
        |
        |int my_global = 45;
        |
        |int test() { return 0; }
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
        |}""".stripMargin

      file.parseAll(test).value should matchPattern {
        case ast.Source(_, LibraryInclude(_, "stdio.h") :: Nil, _) =>
      }

      file.parseAll(test).value.functions.head should matchPattern {
        case FunctionDefinition(
              _,
              "test",
              Some(Block(_, BasicStatement(_, "return 0;") :: Nil))
            ) =>
      }

      file.parseAll(test).value.functions(1) should matchPattern {
        case FunctionDefinition(
              _,
              "doubler",
              Some(
                Block(
                  _,
                  List(
                    BasicStatement(_, "int y = x + 1;"),
                    ForStatement(
                      _,
                      Block(
                        _,
                        List(BasicStatement(_, "printf(\"%d\\n\", i);"))
                      )
                    ),
                    BasicStatement(_, "return x * 2;")
                  )
                )
              )
            ) =>
      }

      file.parseAll(test).value.functions(2) should matchPattern {
        case FunctionDefinition(
              _,
              "main",
              Some(
                Block(
                  _,
                  List(
                    BasicStatement(_, "printf(\"Hello %d\", doubler(6));"),
                    BasicStatement(_, "return 0;")
                  )
                )
              )
            ) =>
      }
    }
    "test2.c" in {
      val test = """#include <stdio.h>
        |
        |long factorial(long n)
        |{
        |    if (n == 0)
        |    {
        |        return 1;
        |    }
        |    else
        |    {
        |        return n * factorial(n - 1);
        |    }
        |}
        |
        |int main(int argc, char **argv)
        |{
        |    if (argc <= 1)
        |    {
        |        printf("Please input a number.\n");
        |    }
        |    else
        |    {
        |        long n = 0;
        |        sscanf(argv[1], "%ld", &n);
        |
        |        printf("The factorial of %ld is %ld.\n", n, factorial(n));
        |    }
        |    return 0;
        |}""".stripMargin

      file.parseAll(test).value should matchPattern {
        case ast.Source(_, LibraryInclude(_, "stdio.h") :: Nil, _) =>
      }

      file.parseAll(test).value.functions.head should matchPattern {
        case FunctionDefinition(
              _,
              "factorial",
              Some(
                Block(
                  _,
                  List(
                    IfStatement(
                      _,
                      Block(_, List(BasicStatement(_, "return 1;"))),
                      Some(
                        Block(
                          _,
                          List(
                            BasicStatement(_, "return n * factorial(n - 1);")
                          )
                        )
                      )
                    )
                  )
                )
              )
            ) =>
      }
      file.parseAll(test).value.functions(1) should matchPattern {
        case FunctionDefinition(
              _,
              "main",
              Some(
                Block(
                  _,
                  List(
                    IfStatement(
                      _,
                      Block(
                        _,
                        List(
                          BasicStatement(
                            _,
                            "printf(\"Please input a number.\\n\");"
                          )
                        )
                      ),
                      Some(
                        Block(
                          _,
                          List(
                            BasicStatement(_, "long n = 0;"),
                            BasicStatement(
                              _,
                              "sscanf(argv[1], \"%ld\", &n);"
                            ),
                            BasicStatement(
                              _,
                              "printf(\"The factorial of %ld is %ld.\\n\", n, factorial(n));"
                            )
                          )
                        )
                      )
                    ),
                    BasicStatement(_, "return 0;")
                  )
                )
              )
            ) =>
      }

    }

  }

  // Unused...
  /*"identifiers" - {
    "invalid" in {
      identifier.parseAll("").isLeft should be(true)
      identifier.parseAll("1").isLeft should be(true)
      identifier.parseAll("9").isLeft should be(true)
      identifier.parseAll("\n").isLeft should be(true)
    }
    "valid" in {
      identifier.parseAll("a").isRight should be(true)
      identifier.parseAll("_").isRight should be(true)
      identifier.parseAll("_1").isRight should be(true)
      identifier.parseAll("a2").isRight should be(true)
    }
  }
  "literals" - {
    "integral" in {
      integerLiteral.parseAll("a").isLeft should be(true)
      integerLiteral.parseAll("").isLeft should be(true)
      integerLiteral.parseAll("_").isLeft should be(true)
      integerLiteral.parseAll("\n").isLeft should be(true)
      integerLiteral.parseAll("12.").isLeft should be(true)
      integerLiteral.parseAll(".2").isLeft should be(true)

      integerLiteral.parseAll("1").value.value should be(1)
      integerLiteral.parseAll("0").value.value should be(0)
      integerLiteral.parseAll("4785192").value.value should be(4785192)

    }
    "float" in {
      floatLiteral.parseAll("a").isLeft should be(true)
      floatLiteral.parseAll("").isLeft should be(true)
      floatLiteral.parseAll("_").isLeft should be(true)
      floatLiteral.parseAll("\n").isLeft should be(true)
      floatLiteral.parseAll("12").isLeft should be(true)
      floatLiteral.parseAll("2").isLeft should be(true)

      floatLiteral.parseAll(".12").value.value.toDouble should be(0.12 +- 0.2)
      floatLiteral.parseAll("0.12").value.value.toDouble should be(0.12 +- 0.2)
      floatLiteral.parseAll("12.12").value.value.toDouble should be(
        12.12 +- 0.2
      )
    }
  }
   */
