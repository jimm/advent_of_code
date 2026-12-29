#!/usr/bin/env ruby
#
# Peaceful Parlor

require_relative '../day'
require_relative 'board_day09'

class Day09 < Day
  def do_part1(lines)
    board = Board.new(lines)
    board.repair!
    board.print_time
  end

  def do_part2(lines)
    puts '---- DO_PART2 --------------------------------' if $DEBUG
    board = Board.new(lines)
    board.repair!
    board.fill_in!
    puts if $DEBUG
    puts board if $DEBUG
    board.print_time
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
