package parser

import org.scalatest.*
import freespec.*
import matchers.*

class cParserTest extends AnyFreeSpec with should.Matchers with EitherValues:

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

  "identifiers" - {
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

  "expressions" - {}

  "statements" - {}

  "functions" - {}

  "programs" - {}
