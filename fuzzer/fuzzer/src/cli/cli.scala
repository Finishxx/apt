package fuzzer
package cli

import os.*
import mainargs.*

implicit object PathRead extends TokensReader.Simple[os.Path]:
  def shortName = "path"

  def read(strs: Seq[String]): Either[String, Path] = Right(
    os.Path(strs.head, os.pwd)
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
    "input",
    'i',
    """
      |[stdin|file]; if stdin, then send inputs through stdin to the fuzzed program.
      |If file, it should send them by creating a file and passing it as the first argument of the fuzzed program.""".stripMargin
  )
  input: os.Path
): Unit = ???

def main(args: Array[String]): Unit = Parser(this).runOrExit(args)
