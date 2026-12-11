#!/usr/bin/env ruby
#
# Sprawling Warehouse

require_relative '../day'

class Day11 < Day
  PART_1_START = 2026
  PART_2_GOAL = 2026
  PART_2_UPPER_BOUND = 2030

  def do_part1(lines)
    prog = compile(lines)
    run_program(prog, PART_1_START)
  end

  def do_part2(lines)
    prog = compile(lines)

    # For the test program, as inputs increase, outputs start high and
    # decrease by 1 until they get near 2026, then they bobble around 2026,
    # then they start increasing without bounds. So find a lower input bound
    # then walk through all input values until the outputs start increasing.
    #
    # HOWEVER, this solution isn't working.

    start = lower_bound(prog)
    acc = PART_2_UPPER_BOUND
    num_solutions = 0
    start -= 100 # DEBUG
    while acc <= PART_2_UPPER_BOUND
      acc = run_program(prog, start)
      num_solutions += 1 if acc == PART_2_GOAL
      start += 1
    end
    num_solutions
  end

  def run_program(prog, start)
    acc = start
    eval(prog)
    puts "#{start} => #{acc}" if $DEBUG
    acc
  end

  def lower_bound(prog)
    acc = run_program(prog, 0)
    acc - PART_2_UPPER_BOUND
  end

  def compile(lines)
    lines.join("\n")
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
