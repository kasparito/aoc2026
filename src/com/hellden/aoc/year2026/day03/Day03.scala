package com.hellden.aoc.year2026.day01

import com.hellden.aoc.year2025.{Day, SolutionFirst, SolutionFull}
import com.hellden.grid.Direction.*
import com.hellden.grid.{Grid, Position}

object Day03 extends Day[BigInt](3):
  override val answers: List[List[BigInt]] = List(
    List(1, 1),
    List(1, 1),
    List(1, 1),
    List(1, 5),
    List(5, 6),
    List(30, 50),
    List(270, 821)
  )

case class Day03(input: String) extends SolutionFull[BigInt]:

  private val grid = Grid(input.linesIterator.toSeq)

  def part1: BigInt =
    val squares =
      for
        row <- grid.rows
        cell <- row
        if cell.value == '#'
        size <- 1 until grid.horisontalBounds.end - cell.position.x
        topRight <- cell.move(E, size)
        if topRight.value == '#'
        bottomRight <- topRight.move(S, size)
        if bottomRight.value == '#'
        bottomLeft <- bottomRight.move(W, size)
        if bottomLeft.value == '#'
      yield
        (cell, size)
    squares.size

  def part2: BigInt =
    grid.find('#').foldLeft(BigInt(0)): (acc, upperLeft) =>
      val squares = for
        x <- upperLeft.position.x + 1 to grid.horisontalBounds.end
        y <- grid.verticalBounds.start to upperLeft.position.y
        upperRight <- grid.cellAt(Position(x, y))
        if upperRight.value == '#'
        dx = upperRight.position.x - upperLeft.position.x
        dy = upperLeft.position.y - upperRight.position.y
        lowerRight <- upperRight.move(S, dx).flatMap(_.move(E, dy))
        if lowerRight.value == '#'
        lowerLeft <- upperLeft.move(S, dx).flatMap(_.move(E, dy))
        if lowerLeft.value == '#'
      yield 1
      acc + squares.sum
