package com.hellden.aoc.year2026.day05

import com.hellden.aoc.year2026.*
import com.hellden.aoc.year2026.day05.Button.*

import scala.annotation.tailrec

object Day05 extends Day[BigInt](5):
  override val answers: List[List[BigInt]] = List(
    List(4268, 35332647),
    List(14771, 43203833)
  )

enum Button:

  def apply(screen: String): String =
    val newScreen = this match
      case Append(digit: Int) =>
        if screen == "0" then
          digit.toString
        else
          screen + digit.toString
      case Multiply(digit: Int) =>
        (BigInt(screen) * digit).toString
      case Divide(digit: Int) =>
        (BigInt(screen) / digit).toString
      case Replace(digit1: Int, digit2: Int) =>
        screen.replace(digit1.toString, digit2.toString)
      case Octal =>
        BigInt(screen).toString(8)
      case Backspace =>
        if screen.length == 1 then
          "0"
        else
          screen.dropRight(1)
    if newScreen.length > 4 then screen else newScreen

  case Append(digit: Int)
  case Multiply(digit: Int)
  case Divide(digit: Int)
  case Replace(digit1: Int, digit2: Int)
  case Octal
  case Backspace

case class Day05(input: String) extends SolutionFull[BigInt]:

  private val buttons = input.linesIterator.toList.head.split(' ').toSet.map:
    case "[bksp]" => Backspace
    case "[oct]" => Octal
    case s"[*$digit]" => Multiply(digit.toInt)
    case s"[/$digit]" => Divide(digit.toInt)
    case s"[$digit1->$digit2]" => Replace(digit1.toInt, digit2.toInt)
    case s"[$digit]" => Append(digit.toInt)

  def part1: BigInt =
    val nums = for
      button1 <- buttons
      screen1 = button1("0")
      button2 <- buttons
      screen2 = button2(screen1)
      button3 <- buttons
      screen3 = button3(screen2)
    yield BigInt(screen3)
    nums.sum

  def part2: BigInt =

    @tailrec
    def pressButtons(checkScreens: List[String], seen: Set[String]): BigInt =
      checkScreens match
        case Nil =>
          seen.map(BigInt.apply).sum
        case screen :: remaining =>
          val results = buttons.flatMap: button =>
            button(screen) match
              case result if seen(result) => None
              case result => Some(result)
          pressButtons(results.toList ::: remaining, seen ++ results)

    pressButtons(List("0"), Set.empty)
