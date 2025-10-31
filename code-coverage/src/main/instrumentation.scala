package instrumentation

import ast.*
import parsing.*

/** Calculates how to instrument each file found in [[sourceDir]] */
def instrument(sourceDir: os.Path): (os.Path, String) =
  // Parse sources
  val sources = os.list(sourceDir).filter(os.isFile).filter(_.endsWith(".c"))
  val parsed = sources.map(f =>
    f -> file
      .parseAll(os.read(f))
      .getOrElse(throw Exception(s"Couldn't parse $f!"))
  )
  // Find the main function
  val mains = parsed
    .map(_._2)
    .flatMap(file => file.functions.map(file -> _))
    .filter(_._2.isDefined)
    .filter(_._2.name == "main")
  val main: (Source, FunctionDefinition) =
    if mains.size >= 2 then throw Exception("There are more than one main!")
    else mains.headOption.getOrElse(throw Exception("No main function found!"))
  if !main._2.isDefined then throw Exception("Undefined main!")
  // Find out where to put instrumentation
  val described = parsed.map(describeFile)
  // Instrument main with setup code
  ???
  // Instrument all files
  ???

/** What is the name of the file and where to put instrumentation */
case class FileDescription(file: os.Path, instrumentationSites: List[CodeLoc])

def describeFile(file: os.Path, source: Source): FileDescription =
  // !!! Need to distinct them to remove the cases `if () {asd;}`
  FileDescription(file, sites(source).distinct)

/**
 * For each viable node find out where to put it. Just one for each line!
 *
 * Basically every IfStatement, WhileStatement, ForStatement, and BasicStatement
 * emit the start of their line. We can't put a line before FunctionDefinition,
 * therefore, if there is one, we put it instead before the first statement.
 */
def sites(node: AstNode): List[CodeLoc] =
  node match
    case Source(_, _, functions) => functions.flatMap(sites).distinct
    case FunctionDefinition(span, _, body) =>
      body match
        case None => Nil
        // When the function is empty, put it right after `{`
        case Some(block @ Block(_, Nil)) =>
          List(block.firstLoc)
        case Some(body) =>
          // Distinct to remove duplicate sites before function definition
          val bodySites = sites(body).distinct
          // Need to move the start to after the function definition
          if bodySites.headOption.exists(_.line == span.startLine) then
            body.firstLoc :: bodySites.tail
          else bodySites
    case Comment(_, _)          => Nil
    case CharacterLiteral(_, _) => Nil
    case StringLiteral(_, _)    => Nil
    case statement: Statement =>
      statement match
        case BasicStatement(span, _)    => List(span.start.lineStart)
        case WhileStatement(span, body) => span.start.lineStart :: sites(body)
        case IfStatement(span, body, else_) =>
          val `else` = else_.map(sites).getOrElse(Nil)
          (span.start.lineStart :: sites(body) ++ `else`).distinct
        case ForStatement(span, body) =>
          (span.start.lineStart :: sites(body)).distinct
        case Block(span, statements) => statements.flatMap(sites).distinct

// Create a new file where we keep the instrumentation code

val instrumentationFileName: String = "instrumentation.c"
val instrumentationFileInclude: String = "#include \"instrumentation.c\""

def initializeLineCounter(fileName: String, lineCount: Int): String =
  s"for (int i = 0; i < $lineCount; i++) { $fileName[i] = 0; }"

// Add a line to the main initializing the instrumentation
