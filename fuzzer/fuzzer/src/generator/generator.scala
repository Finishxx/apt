package fuzzer
package generator

import scala.util.Random

/** TODO: Maybe make it more general? */
type Generator = (Int, IndexedSeq[Byte]) => CString

type CString = Array[Byte]

val nullByte: Byte = 0

/** Generates a random C-style string */
def randomCString(
  maxLength: Int,
  characterRange: IndexedSeq[Byte] = (1 to 255).map(_.toByte)
): CString =
  require(!characterRange.contains(nullByte))
  require(maxLength >= 0)
  require(characterRange.distinct == characterRange)

  val contentLength = Random.nextInt(maxLength + 1)
  Array.fill(contentLength - 1)(
    characterRange(Random.nextInt(characterRange.size))
  ) :+ nullByte
