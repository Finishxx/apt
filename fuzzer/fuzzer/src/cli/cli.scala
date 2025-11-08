package fuzzer
package cli

import os.*
import mainargs.*

import scala.collection.immutable.{AbstractSeq, LinearSeq}

implicit object PathRead extends TokensReader.Simple[os.Path]:
  def shortName = "path"

  def read(strs: Seq[String]): Either[String, Path] = Right(
    os.Path(strs.head, os.pwd)
  )

implicit object InputTypeReader extends TokensReader.Simple[InputType]:
  def shortName = "input-type"

  def read(strs: Seq[String]): Either[String, InputType] =
    strs match
      case Seq("file")  => Right(InputType.File)
      case Seq("stdin") => Right(InputType.Stdin)
      case _ => Left("Incorrect input type! Expected either 'file' or 'stdin'")

/** What the fuzzed program expects to receive as input */
enum InputType:
  /** Data passed through a file as argument passed as the first parameter */
  case File

  /** Data passed through standard input */
  case Stdin

/** Configuration of the fuzzer */
case class FuzzerConfig(
                         program: os.Path,
                         output: os.Path,
                         minimize: Boolean,
                         inputType: InputType
)

@main
def fuzz(
  @arg("program", 'p', "Input binary with ASAN enabled")
  program: os.Path,
  @arg(
    "output",
    'o',
    "output the results in the directory"
  )
  output: os.Path,
  @arg(
    "minimize",
    'm',
    "[0|1] to activate or deactivate the minimization. If minimization is deactivated, you do not have to have the fields related to the minimization in the results."
  )
  minimize: Boolean,
  @arg(
    "generator",
    'i',
    """
      |[stdin|file]; if stdin, then send inputs through stdin to the fuzzed program.
      |If file, it should send them by creating a file and passing it as the first argument of the fuzzed program.""".stripMargin
  )
  input: InputType,
  @arg(
    "timeout",
    't',
    "The timeout in seconds before your fuzzer will be asked to stop, not implemented atm!"
  )
  timeout: Option[Int]
): Unit =
  require(os.isExecutable(program))
  require(os.isDir(output))

  FuzzerConfig(
    program = program,
    output = output,
    minimize = minimize,
    inputType = input
  )

def main(args: Array[String]): Unit = Parser(this).runOrExit(args)
