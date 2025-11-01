package instrumentation

import ast.*
import parsing.*

case class File(path: os.Path, content: String)

def parseFile(file: File): ParsedFile =
  ParsedFile(
    file.path,
    file.content,
    source
      .parseAll(file.content)
      .getOrElse(throw Exception(s"Couldn't parse ${file.path}!"))
  )

case class ParsedFile(path: os.Path, content: String, source: Source):
  val file: File = File(path, content)

case class InstrumentedFile(
  path: os.Path,
  content: String,
  source: Source,
  instrumentationSites: List[CodeLoc]
):
  /** File name e.g., main.c */
  val name: String = path.last

  /** Identifies the file e.g., main */
  val id: String = path.baseName

extension (file: InstrumentedFile)
  def mangled: String = s"instrument__${file.id}"
  def `import`: String = s"#include \"${file.name}\""

val instrumentationFile: String = "instrumentation.c"
val instrumentationSetup: String = "instrumentation_setup();"
val instrumentationSetupImport: String =
  s"#include \"$instrumentationFile\""

/** Given files and their contents return instrumented contents */
def instrument(sources: List[(os.Path, String)]): List[(os.Path, String)] =
  assume(sources.nonEmpty)
  // Parse sources
  val files: List[File] = sources.map(File.apply)
  val parsed: List[ParsedFile] = files.map(parseFile)
  // Find the main function
  val mains: List[(ParsedFile, FunctionDefinition)] = parsed
    .flatMap(file => file.source.functions.map(file -> _))
    .filter(_._2.isDefined)
    .filter(_._2.name == "main")
  // Handle the case when there are more than one main functions
  val main: (ParsedFile, FunctionDefinition) =
    if mains.size >= 2 then throw Exception("There are more than one main!")
    else mains.headOption.getOrElse(throw Exception("No main function found!"))
  if !main._2.isDefined then throw Exception("Undefined main!")
  // Find out where to put instrumentation
  val described = parsed.map(describeFile)
  // Instrument main with setup code
  ???
  // Instrument all files
  ???

/**
 * Applies the [[instrumentation]] string to the [[content]] at given
 * [[location]]
 */
def applyInstrumentation(
  instrumentation: String,
  content: String,
  location: CodeLoc
): String =
  val lines = content.linesIterator.toArray
  assume(location.line <= lines.length)
  assume(location.col <= lines(location.line).length)
  val oldLine = lines(location.line)
  val (left, right) = oldLine.splitAt(location.col)
  val newLine = left ++ instrumentation ++ right
  val newLines = lines.updated(location.line, newLine)
  newLines.mkString("\n") ++ "\n"

/** Instruments a file - adds the line counting and import */
def instrumentFile(file: InstrumentedFile): String =
  val instrumented = file.instrumentationSites.foldRight(file.content)((loc, content) =>
    val instrumentation = s"${file.mangled}[${loc.line}]++;"
    applyInstrumentation(instrumentation, content, loc)
  )
  s"$instrumentationSetupImport\n" ++ instrumented

/** Instruments the main - adds the initial call */
def setupMain(file: InstrumentedFile, main: FunctionDefinition): String =
  val instrumentationSetup: String = "instrumentation_setup();"
  ???

/** Calculates the setup file */
def setupFile(files: List[InstrumentedFile]): String = ???

def describeFile(file: ParsedFile): InstrumentedFile =
  // !!! Need to distinct them to remove the cases `if () {asd;}`
  InstrumentedFile(
    file.path,
    file.content,
    file.source,
    sites(file.source).distinct
  )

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

def initializeLineCounter(fileName: String, lineCount: Int): String =
  s"for (int i = 0; i < $lineCount; i++) { $fileName[i] = 0; }"

// Add a line to the main initializing the instrumentation
