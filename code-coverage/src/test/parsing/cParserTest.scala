package parser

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
    "basicStatements" in {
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
  }

  "expressions" - {}

  "functions" - {}

  "programs" - {}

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
