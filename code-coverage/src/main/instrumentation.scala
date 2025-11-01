package instrumentation

import ast.*
import os.RelPath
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
  private val id: String = path.baseName

  /** Mangled name */
  val mangled: String = s"instrument__$id"

  /** Number of lines in the original file */
  val originalLines: Int = content.linesIterator.toArray.length

  /** Number of instrumented lines */
  val instrumentedLines: Int = instrumentationSites.size

  /** Identifier of the hit counter */
  val counterId: String = s"$mangled"

  /** Definition of the counter */
  val counterDefinition: String = s"int $counterId[$originalLines];"

  /** Function to initialize the file */
  val initCounter: String =
    s"void ${mangled}__init() {for (int i = 0; i < $originalLines; i++) {$counterId[i] = 0;}}"

val instrumentationFile: String = "instrumentation.c"
val instrumentationSetup: String = "instrumentation_setup();"
val instrumentationSetupImport: String =
  s"#include \"$instrumentationFile\""

/** Given files and their contents return instrumented contents */
def instrument(sources: List[(os.Path, String)]): List[(RelPath, String)] =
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
  val described: List[InstrumentedFile] = parsed.map(describeFile)
  // Instrument main with setup code
  described.map(file =>
    RelPath(file.name) -> {
      val res = instrumentFile(file)
      if file.path == main._1.path then setupMain(res, main._2)
      else res
    }
  ) :+ setupInstrumentation(described)

def setupInstrumentation(files: List[InstrumentedFile]): (RelPath, String) =
  val includes: String =
    "#include <stdio.h>\n#include <stdlib.h>\n" ++ "\n"

  val initializations: String = files
    .map(file => s"${file.counterDefinition}\n${file.initCounter}\n")
    .mkString("\n")

  val scaffold: String =
    s"""
     |void print_result(int* hits, int linesTotal, int instrumentedLines, char* filename) {
     |  int linesHitCount = 0;
     |  printf("SF:tests/%s\\n", filename);
     |
     |  for (int i = 0; i < linesTotal; i++) {
     |    if (hits[i] == 0)
     |      continue;
     |
     |    linesHitCount++;
     |    printf("DA:%d,%d\\n", i + 1, hits[i]);
     |  }
     |  printf("LH:%d\\n", linesHitCount);
     |  printf("LF:%d\\}", instrumentedLines);
     |  printf("end_of_record\\n");
     |}
     |
     |
     |void instrumentation_atexit() {
     |  printf("TN:test\\n");
     |
     |  ${files
        .map(file =>
          s"print_result(${file.counterId}, ${file.originalLines}, ${file.instrumentedLines}, \"${file.name}\");"
        )
        .mkString("\n") ++ "\n"}
     |
     |}
     |
     |void instrumentation_setup() {
     | ${files.map(file => s"${file.mangled}__init();").mkString("\n") ++ "\n"}
     | atexit(instrumentation_atexit);
     |}
     |
     |
     |
     |""".stripMargin

  RelPath(instrumentationFile) -> (includes ++ initializations ++ scaffold)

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
  val instrumented =
    file.instrumentationSites.foldRight(file.content)((loc, content) =>
      // line + 2, because we are a) numbering from 0 in loc b) #include "instrumentation.c"
      val instrumentation = s"${file.mangled}[${loc.line + 2}]++;"
      applyInstrumentation(instrumentation, content, loc)
    )
  s"$instrumentationSetupImport\n" ++ instrumented

/** Instruments the main - adds the initial call */
def setupMain(content: String, main: FunctionDefinition): String =
  applyInstrumentation(
    "instrumentation_setup();",
    content,
    // The #include "instrumentation.c" is already added! => +1 line
    {
      val afterBracket = main.body.get.afterBracket
      afterBracket.copy(line = afterBracket.line + 1)
    }
  )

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
          List(block.afterBracket)
        case Some(body) =>
          // Distinct to remove duplicate sites before function definition
          val bodySites = sites(body).distinct
          // Need to move the start to after the function definition
          if bodySites.headOption.exists(_.line == span.startLine) then
            body.afterBracket :: bodySites.tail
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
