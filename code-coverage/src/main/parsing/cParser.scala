package parsing

import ast.*
import cats.parse.Rfc5234.*
import cats.parse.{Parser0, Parser as P}

def span[A](parser: P[A]): P[(Span, A)] =
  (P.product01(P.caret, parser) ~ P.caret).map { case ((start, value), end) =>
    (Span(CodeLoc(start.line, start.col), CodeLoc(end.line, end.col)), value)
  }

def span0[A](parser: Parser0[A]): Parser0[(Span, A)] =
  (P.caret ~ parser ~ P.caret).map { case ((start, value), end) =>
    (Span(CodeLoc(start.line, start.col), CodeLoc(end.line, end.col)), value)
  }

val newLine: Parser0[Unit] = lf | crlf | P.end

val lineComment: P[String] =
  P.string("//") *> (vchar | digit).repAs0[String] <* newLine

val blockComment: P[String] =
  P.string("/*") *> P.anyChar.repUntil0(P.string("*/")).string <* P.string("*/")

/**
 * A "comment" is a sequence of characters beginning with a forward
 * slash/asterisk combination (\/\*) that is treated as a single white-space
 * character by the compiler and is otherwise ignored.
 */
val comment: P[Comment] =
  span(lineComment.backtrack | blockComment).map(Comment.apply)

/**
 * Space, tab, line feed (newline), carriage return, form feed, and vertical tab
 * characters are called "white-space characters".
 */
val whitespace: P[Unit] =
  P.charIn(' ', '\t', '\n', '\r', '\f', 11).void | comment.void

val nonNewLineWs: P[Unit] =
  P.charIn(' ', '\t', 11).void

val ws: P[Unit] = whitespace.rep.void

val ws0: Parser0[Unit] = whitespace.rep0.void

val include: P[Include] =
  val start: P[Unit] = P.char('#') *> P.string("include") *> nonNewLineWs
  val fileInclude: P[String] =
    val delim = P.char('"')
    start *> delim *> P.anyChar.repUntil(delim).string <* delim

  val libraryInclude: P[String] =
    val leftDelim = P.char('<')
    val rightDelim = P.char('>')
    start *> leftDelim *> P.anyChar.repUntil(rightDelim).string <* rightDelim

  span(fileInclude).map(FileInclude.apply).backtrack | span(libraryInclude).map(
    LibraryInclude.apply
  )

/** Hopefully crazy no escaping! */
val characterLiteral: P[CharacterLiteral] =
  span(char.surroundedBy(P.charIn('\''))).map(CharacterLiteral.apply)

/** Hopefully no crazy escaping and multi-line strings, please! */
val stringLiteral: P[StringLiteral] =
  val strQuot = P.char('"')
  val strLit: P[String] =
    (strQuot *> char.repUntil0(strQuot) <* strQuot).map(_.mkString(""))
  span(strLit).map(StringLiteral.apply)

/**
 * First discards strings and chars, then parses anything. Especially useful for
 * e.g., if `(a == ")")` -> correctly parse the end of a condition
 */
val anyDiscardString: P[String] =
  (characterLiteral.backtrack | stringLiteral.backtrack | P.anyChar).string

/** Basically anything that ends with a ';' */
val basicStatement: P[BasicStatement] =
  val endOfStatement: P[Unit] = P.char(';')
  // Try to get the ';' contained in strings and char literals out of the way first
  val body = anyDiscardString

  span(P.product01(body.repUntil0(endOfStatement), endOfStatement).string)
    .map(BasicStatement.apply)

/**
 * A statement can be an if statement, a block, or a basic statement.
 */
val statement: P[Statement] = P.defer {
  (ifStatement: P[Statement]).backtrack |
    (blockStatement: P[Statement]).backtrack |
    (whileStatement: P[Statement]).backtrack |
    (forStatement: P[Statement]).backtrack |
    (basicStatement: P[Statement]).backtrack
}

val blockStatement: P[Block] = P.defer {
  val lPar = P.string("{")
  val rPar = P.string("}")
  val statements: P[List[Statement]] =
    (lPar ~ ws0) *> statement.surroundedBy(ws0).repUntil0(rPar) <* (ws0 ~ rPar)
  span(statements).map(Block.apply)
}

val condition: P[String] =
  val leftPar = P.string("(")
  val rightPar = P.string(")")
  (leftPar ~ anyDiscardString.repUntil0(rightPar) ~ rightPar).string

val ifStatement: P[IfStatement] = P.defer {
  val ifKw = P.string("if")

  val `else`: P[Statement] = P.string("else") *> ws0 *> statement
  span(ifKw *> ws0 *> condition *> ws0 *> blockStatement ~ (ws0 *> `else`).?)
    .map { case (span, (block, el)) =>
      IfStatement(span, block, el)
    }
}

val whileStatement: P[WhileStatement] = P.defer {
  val whileKw = P.string("while")
  span(whileKw *> ws0 *> condition *> ws0 *> blockStatement)
    .map(WhileStatement.apply)
}

val forStatement: P[ForStatement] = P.defer {
  val forKw = P.string("for")
  span(forKw *> ws0 *> condition *> ws0 *> blockStatement)
    .map(ForStatement.apply)
}

val functionDefinition: P[FunctionDefinition] =
  span(
    (P.anyChar.repUntil(ws) *> ws0 *> P.anyChar
      .repUntil(
        ws | condition
      )
      .backtrack
      .string <* condition *> ws0) ~
      (blockStatement.map(Some(_)) | P.char(';').as(None))
  ).map { case (span, (name, body)) => FunctionDefinition(span, name, body) }

val source: Parser0[Source] =
  span0[(List[ast.Include], List[ast.FunctionDefinition])](
    (ws0.with1 *> (include.backtrack | functionDefinition.backtrack | basicStatement.void) <* ws0).rep0
      .map(
        _.filterNot(a => a.isInstanceOf[Unit])
          .partitionMap[ast.Include, ast.FunctionDefinition] {
            case inc: ast.Include            => Left(inc)
            case fun: ast.FunctionDefinition => Right(fun)
          }
      )
  ).map { case (span, (includes, functions)) =>
    Source(span, includes, functions)
  }

// Unused, since for the assignment we require a truly rudimentary understanding
// of the C language
/*
/** identifier is nondigit | identifier nondigit | identifier digit */
val identifier: P[Identifier] =
  val nonDigit: P[Char] = alpha | P.charIn('_')
  val idString: P[String] = (nonDigit ~ (nonDigit | digit).rep0).string
  span(idString).map(Identifier.apply)

val integerLiteral: P[IntegerLiteral] =
  span(digit.repAs[String].map(_.toInt)).map(IntegerLiteral.apply)

/** Let's use the easiest variant for now */
val floatLiteral: P[FloatLiteral] =
  val floatNum: P[Float] =
    (P.product01(digit.rep0, P.charIn('.')) ~ digit.rep0).string
      .map(_.toFloat)
  span(floatNum).map(FloatLiteral.apply)



/** Just the supported ones */
object Keywords:
  val break: P[Unit] = P.string("auto")
  val `case`: P[Unit] = P.string("case")
  val char: P[Unit] = P.string("char")
  val continue: P[Unit] = P.string("continue")
  val double: P[Unit] = P.string("double")
  val `else`: P[Unit] = P.string("else")
  val float: P[Unit] = P.string("float")
  val `for`: P[Unit] = P.string("for")
  val `if`: P[Unit] = P.string("if")
  val int: P[Unit] = P.string("int")
  val long: P[Unit] = P.string("long")
  val `return`: P[Unit] = P.string("return")
  val short: P[Unit] = P.string("short")
  val void: P[Unit] = P.string("short")
  val `while`: P[Unit] = P.string("short")

  val keywords: P[Unit] =
    break | `case` | char | continue | double | `else` | float | `for` | `if` | int | long | `return` | short | void | `while`
 */
