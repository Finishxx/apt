package fuzzer
package generator

import scala.util.Random

type CString = Array[Byte]

val nullByte: Byte = 0

/** Generates a random C-style string */
def randomCString(
  length: Int,
  characterRange: IndexedSeq[Byte]
): CString =
  require(!characterRange.contains(nullByte))
  require(length >= 0)
  require(characterRange.distinct == characterRange)

  if length == 0 then IndexedSeq(nullByte)
  Array.fill(length - 1)(
    characterRange(Random.nextInt() % characterRange.size)
  ) :+ nullByte
