#!/usr/bin/env ruby
#
# Peaceful Parlor

require_relative '../day'
require_relative '../map'

class Day09 < Day
  # Maps traces to the pattern of [up, down, left, right] free/clear paths.
  CLEAR_PATHS_TO_TRACES = {
    [false, true, false, true] => 'F',
    [false, true, true, false] => '7',
    [true, false, false, true] => 'L',
    [true, false, true, false] => 'J',
    [false, false, true, true] => '-',
    [true, true, false, false] => '|'
  }
  PRINT_TIMES = {
    '|' => 2,
    '-' => 3,
    'F' => 5,
    '7' => 7,
    'L' => 11,
    'J' => 13
  }

  class Board < Map
    def repair!
      num_deduced = 99
      num_deduced = deduce_missing_traces while num_deduced > 0
      self
    end

    def print_time
      sum = 0
      each do |r, c, ch|
        base_time = PRINT_TIMES[ch]
        sum += base_time * (1 + r + c * 1000) if base_time
      end
      sum
    end

    # FIXME: can't just use clear paths
    def deduce_missing_traces
      puts 'deduce_missing_traces' if $DEBUG
      num_deduced = 0
      each do |r, c, ch|
        next unless ch == '.'

        # trace = CLEAR_PATHS_TO_TRACES[find_clear_paths(r, c)]
        clear_paths = find_clear_paths(r, c)
        trace = CLEAR_PATHS_TO_TRACES[clear_paths]
        puts "  at(#{r}, #{c}), clear_paths = #{clear_paths}, trace = #{trace}" if $DEBUG

        if trace
          set(r, c, trace)
          num_deduced += 1
        end
      end
      if $DEBUG
        if num_deduced > 0
          puts "  num_deduced = #{num_deduced}, board ="
          puts self
        else
          puts '  num_deduced = 0'
        end
      end
      num_deduced
    end

    # Returns an array of four bools in order [up, down, left, right] that
    # say if the path is clear in that direction.
    def find_clear_paths(r, c)
      [clear_path?(r, c, -1, 0),
       clear_path?(r, c, 1, 0),
       clear_path?(r, c, 0, -1),
       clear_path?(r, c, 0, 1)]
    end

    def clear_path?(start_r, start_c, dr, dc)
      at(start_r + dr, start_c + dc) == '.'
    end
  end

  def do_part1(lines)
    puts if $DEBUG
    puts '==== start ====' if $DEBUG
    board = Board.new(lines)
    puts board

    board.repair!
    puts '==== repaired ====' if $DEBUG
    puts board

    print_time = board.print_time
    puts "print_time = #{print_time}" if $DEBUG
    print_time
  end

  def do_part2(lines)
    # TODO
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
