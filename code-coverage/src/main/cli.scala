import mainargs.{ParserForMethods, TokensReader, arg, main}
import os.{Path, RelPath}
import instrumentation.*

implicit object PathRead extends TokensReader.Simple[os.Path]:
  def shortName = "path"

  def read(strs: Seq[String]): Either[String, Path] = Right(
    os.Path(strs.head, os.pwd)
  )

@main
def coverage(
  @arg(name = "input", short = 'i', "Input directory to create coverage for")
  sourceDir: os.Path,
  @arg(name = "output", short = 'o', "Output directory")
  outDir: os.Path
): Unit =
  require(
    os.exists(sourceDir) && os.isDir(sourceDir),
    "Expected input source directory to exist and be a directory!"
  )
  require(
    os.exists(outDir) && os.isDir(outDir),
    "Expected output directory to exist and be a directory!"
  )
  println(os.list(sourceDir))
  val sources = os.list(sourceDir).filter(f => os.isFile(f) && f.ext == "c")
  val readSources = sources.map(f => f -> os.read(f))

  for (path, content) <- instrument(readSources.toList) do

    os.write.over(outDir / path, content, createFolders = true)

@main
def benchmark(): Unit = ()

def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
