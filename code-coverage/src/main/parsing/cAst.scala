package ast

import java.util.Optional

trait Loc extends Ordered[Loc]:
  def line: Int
  def col: Int
  def lineStart: Loc

  override def toString: String = s"$line:$col"

/**
 * A source code location of an AST node.
 *
 * @param line
 *   The line number.
 * @param col
 *   The column number.
 */
case class CodeLoc(line: Int, col: Int) extends Loc:
  override def toString: String = s"$line:$col"
  def lineStart: Loc = CodeLoc(line, 0)

  override def compare(that: Loc): Int =
    val d = this.line - that.line
    if d == 0 then this.col - that.col else d

case class Span(start: Loc, end: Loc):
  def startLine: Int = start.line
  def startCol: Int = start.col
  def endLine: Int = end.line
  def endCol: Int = end.col

/** A binary operator */
enum BinaryOperator:
  // toString is automatic
  case +
  case -
  case *
  case /
  case ==
  case !=
  case >
  case <
  case <=
  case >=
object BinaryOperator:
  def apply(s: String): BinaryOperator =
    BinaryOperator.valueOf(s) // Throws different exception than BinaryOperator

/** An unary operator */
enum UnaryOperator:
  // toString is automatic
  case ++
  case --
  case *
  case &
  case !

sealed abstract class AstNode:
  def span: Span

case class Comment(span: Span, content: String) extends AstNode

case class CharacterLiteral(span: Span, value: Char) extends AstNode

case class StringLiteral(span: Span, value: String) extends AstNode

trait Include

case class FileInclude(span: Span, value: String) extends Include

case class LibraryInclude(span: Span, value: String) extends Include

sealed trait Statement extends AstNode

case class BasicStatement(span: Span, value: String) extends Statement

case class IfStatement(span: Span, body: Block, `else`: Option[Statement])
    extends Statement

case class WhileStatement(span: Span, body: Block) extends Statement

case class ForStatement(span: Span, body: Block) extends Statement

case class Block(span: Span, statements: List[Statement]) extends Statement

case class FunctionDefinition(span: Span, name: String, body: Option[Block])
    extends AstNode

/** Immediately discarded... */
case class GlobalDeclaration(span: Span) extends AstNode

case class File(
  span: Span,
  includes: List[Include],
  functions: List[FunctionDefinition]
) extends AstNode
// Unused...
/*
case class Identifier(span: Span, name: String) extends AstNode

case class IntegerLiteral(span: Span, value: Int) extends AstNode

case class FloatLiteral(span: Span, value: Float) extends AstNode


case class Type(span: Span, string: String) extends AstNode

case class Parameter(span: Span, name: String, `type`: Type) extends AstNode

case class Fun(
  span: Span,
  parameters: List[Parameter],
  body: Block,
  `return`: Type
) extends AstNode
 */
