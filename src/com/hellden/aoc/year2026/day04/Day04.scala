package com.hellden.aoc.year2026.day04

import com.hellden.aoc.year2025.{Day, SolutionFirst, SolutionFull}

import scala.annotation.tailrec

object Day04 extends Day[BigInt](4):
  override val answers: List[List[BigInt]] = List(
    List(16, 29),
    List(31, 16),
    List(8122, 1902)
  )

enum Color:

  case r, o, y, g, b, v

  private val char: Char = toString.head

  def matching(char: Char): Boolean =
    char == '?' || char == this.char

case class Instructions(colors: List[Color]):

  def size: Int = colors.size

  private val repeatedInstructions: LazyList[Color] = LazyList.continually(colors).flatten

  def plus(color: Color): Instructions =
    copy(colors = colors :+ color)

  def matching(barcode: List[Char]): Boolean =
    colors.nonEmpty && barcode.zip(repeatedInstructions).forall((char, color) => color.matching(char))

object Instructions:
  val empty: Instructions = Instructions(Nil)

case class Day04(input: String) extends SolutionFull[BigInt]:

  @tailrec
  private def shortest(barcode: List[Char], size: Int, prefixes: List[Instructions]): Option[Instructions] =
    prefixes match
      case Nil =>
        None
      case prefix :: _ if prefix.size == size =>
        Some(prefix)
      case prefix :: remaining =>
        val nextChars = barcode.drop(prefix.size).sliding(1, size).flatten.toSet - '?'
        val nextColors = nextChars.size match
          case 0 => Color.values.toList
          case 1 => List(Color.valueOf(nextChars.head.toString))
          case _ => Nil
        shortest(barcode, size, nextColors.map(prefix.plus) ::: remaining)

  private def shortest(barcode: List[Char]): Option[Instructions] =
    (1 to barcode.size).view.flatMap(shortest(barcode, _, List(Instructions.empty))).headOption

  def part1: BigInt =
    input.linesIterator.flatMap(barcode => shortest(barcode.toList).map(_.size)).sum

  def part2: BigInt =
    shortest(input.linesIterator.mkString.toList).get.size
