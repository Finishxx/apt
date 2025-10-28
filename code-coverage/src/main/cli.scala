import mainargs.{ParserForMethods, TokensReader, arg, main}
import os.Path


implicit object PathRead extends TokensReader.Simple[os.Path]:
  def shortName = "path"

  def read(strs: Seq[String]): Either[String, Path] = Right(
    os.Path(strs.head, os.pwd)
  )

@main
def coverage(
  @arg(name = "input", short = 'i', "Input directory to create coverage for")
  inputDir: os.Path
): Unit =
  require(
    os.exists(inputDir) && os.isDir(inputDir),
    "Expected input directory to exist and be a directory!"
  )

@main
def benchmark(): Unit = ()

def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
