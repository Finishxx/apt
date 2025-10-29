package parser

import ast.{
  BasicStatement,
  Block,
  CharacterLiteral,
  CodeLoc,
  Comment,
  Expression,
  Span,
  Statement,
  StringLiteral
}
import cats.parse.{Parser, Parser0}
import cats.parse.Rfc5234.*
import sun.tools.jstat.Identifier

def span[A](parser: Parser[A]): Parser[(Span, A)] =
  (Parser.product01(Parser.caret, parser) ~ Parser.caret).map {
    case ((start, value), end) =>
      (Span(CodeLoc(start.line, start.col), CodeLoc(end.line, end.col)), value)
  }

val newLine: Parser0[Unit] = lf | crlf | Parser.end

val lineComment: Parser[String] =
  Parser.string("//") *> (vchar | digit).repAs0[String] <* newLine

val blockComment: Parser[String] =
  Parser.string("/*") *> Parser.anyChar
    .repUntil0(Parser.string("*/"))
    .string <* Parser.string("*/")

/**
 * A "comment" is a sequence of characters beginning with a forward
 * slash/asterisk combination (\/\*) that is treated as a single white-space
 * character by the compiler and is otherwise ignored.
 */
val comment: Parser[Comment] =
  span(lineComment.backtrack | blockComment).map(Comment.apply)

/**
 * Space, tab, line feed (newline), carriage return, form feed, and vertical tab
 * characters are called "white-space characters".
 */
val whitespace: Parser[Unit] =
  Parser.charIn(' ', '\t', '\n', '\r', '\f', 11).void | comment.void

val ws: Parser[Unit] = whitespace.rep.void

val ws0: Parser0[Unit] = whitespace.rep0.void

/** Hopefully crazy no escaping! */
val characterLiteral: Parser[CharacterLiteral] =
  span(char.surroundedBy(Parser.charIn('\''))).map(CharacterLiteral.apply)

/** Hopefully no crazy escaping and multi-line strings, please! */
val stringLiteral: Parser[StringLiteral] =
  val strQuot = Parser.char('"')
  val strLit: Parser[String] =
    (strQuot *> char.repUntil0(strQuot) <* strQuot).map(_.mkString(""))
  span(strLit).map(StringLiteral.apply)

/*val expression: Parser[Expression] = ???

val block: Parser[Block] = ???*/

/** Basically anything that ends with a ';' */
val basicStatement: Parser[BasicStatement] =
  val endOfStatement: Parser[Unit] = Parser.char(';')
  // Try to get the ';' contained in strings and char literals out of the way first
  val body =
    characterLiteral.backtrack | stringLiteral.backtrack | Parser.anyChar

  span(Parser.product01(body.repUntil0(endOfStatement), endOfStatement).string)
    .map(BasicStatement.apply)

// Unused, since for the assignment we require a truly rudimentary understanding
// of the C language
/*
/** identifier is nondigit | identifier nondigit | identifier digit */
val identifier: Parser[Identifier] =
  val nonDigit: Parser[Char] = alpha | Parser.charIn('_')
  val idString: Parser[String] = (nonDigit ~ (nonDigit | digit).rep0).string
  span(idString).map(Identifier.apply)

val integerLiteral: Parser[IntegerLiteral] =
  span(digit.repAs[String].map(_.toInt)).map(IntegerLiteral.apply)

/** Let's use the easiest variant for now */
val floatLiteral: Parser[FloatLiteral] =
  val floatNum: Parser[Float] =
    (Parser.product01(digit.rep0, Parser.charIn('.')) ~ digit.rep0).string
      .map(_.toFloat)
  span(floatNum).map(FloatLiteral.apply)



/** Just the supported ones */
object Keywords:
  val break: Parser[Unit] = Parser.string("auto")
  val `case`: Parser[Unit] = Parser.string("case")
  val char: Parser[Unit] = Parser.string("char")
  val continue: Parser[Unit] = Parser.string("continue")
  val double: Parser[Unit] = Parser.string("double")
  val `else`: Parser[Unit] = Parser.string("else")
  val float: Parser[Unit] = Parser.string("float")
  val `for`: Parser[Unit] = Parser.string("for")
  val `if`: Parser[Unit] = Parser.string("if")
  val int: Parser[Unit] = Parser.string("int")
  val long: Parser[Unit] = Parser.string("long")
  val `return`: Parser[Unit] = Parser.string("return")
  val short: Parser[Unit] = Parser.string("short")
  val void: Parser[Unit] = Parser.string("short")
  val `while`: Parser[Unit] = Parser.string("short")

  val keywords: Parser[Unit] =
    break | `case` | char | continue | double | `else` | float | `for` | `if` | int | long | `return` | short | void | `while`
 */
