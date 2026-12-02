package com.hellden.aoc.year2026.day01

import com.hellden.aoc.year2025.{Day, SolutionFirst, SolutionFull}

import scala.annotation.tailrec

object Day02 extends Day[BigInt](2):
  override val answers: List[List[BigInt]] = List(
    List(16, 25),
    List(11, 31),
    List(30, 31),
    List(35, 35),
    List(16, 32),
    List(37, 55),
    List(23, 103),
    List(3865, 6271)
  )

case class Day02(input: String) extends SolutionFull[BigInt]:

  private val waypoints: LazyList[Char] = LazyList.continually("roygbv").flatten

  def part1: BigInt =
    input
      .linesIterator
      .toList
      .head
      .foldLeft((remaining = waypoints, steps = BigInt(0))):
        case ((remaining, steps), next) =>
          val (prefix, suffix) = remaining.tail.span(_ != next)
          (suffix, steps + prefix.length + 1)
      .steps

  def part2: BigInt =

    @tailrec
    def countSteps(program: String, remaining: LazyList[Char], totalSteps: BigInt): BigInt =
      if program.isEmpty then
        totalSteps
      else
        val (next, steps) = program.map(color => color -> remaining.indexOf(color, 1)).maxBy(_._2)
        val (prefix, suffix) = program.span(_ != next)
        countSteps(prefix + suffix.tail, remaining.drop(steps), totalSteps + steps)

    countSteps(input.linesIterator.toList.head, waypoints, 0)
