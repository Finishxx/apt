import mainargs.{ParserForMethods, TokensReader, arg, main}
import os.Path
import instrumentation.*

implicit object PathRead extends TokensReader.Simple[os.Path]:
  def shortName = "path"

  def read(strs: Seq[String]): Either[String, Path] = Right(
    os.Path(strs.head, os.pwd)
  )

@main
def coverage(
  @arg(name = "input", short = 'i', "Input directory to create coverage for")
  sourceDir: os.Path
): Unit =
  require(
    os.exists(sourceDir) && os.isDir(sourceDir),
    "Expected input source directory to exist and be a directory!"
  )
  val sources = os.list(sourceDir).filter(os.isFile).filter(_.endsWith(".c"))
  val readSources = sources.map(f => f -> os.read(f))
  instrument(readSources.toList)

@main
def benchmark(): Unit = ()

def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
