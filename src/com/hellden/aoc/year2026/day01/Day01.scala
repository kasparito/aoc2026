package com.hellden.aoc.year2026.day01

import com.hellden.aoc.year2025.{Day, SolutionFirst, SolutionFull}

object Day01 extends Day[BigInt](1):
  override val answers: List[List[BigInt]] = List(
    List(186276, 193050),
    List(112105312, 142554384)
  )

case class Day01(input: String) extends SolutionFull[BigInt]:

  private val sortedNumbers: List[BigInt] =
    input.linesIterator.toList.groupMapReduce(BigInt(_))(_ => BigInt(1))(_ + _).toList.sortBy(_._2).map(_._1)

  def part1: BigInt =
    sortedNumbers.takeRight(3).product

  def part2: BigInt =
    sortedNumbers.take(3).product
