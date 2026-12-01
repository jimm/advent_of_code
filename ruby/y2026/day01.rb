#!/usr/bin/env ruby
#
# Dusty Shed

require_relative '../day'

class Day01 < Day
  def do_part1(lines)
    lines.map(&:to_i)
         .tally                    # get frequences as a hash
         .to_a                     # [val, freq] pairs
         .sort_by { |val, freq| freq }
         .reverse
         .take(3)
         .map(&:first)
         .reduce(&:*)
  end

  def do_part2(lines)
    lines.map(&:to_i)
         .tally                    # get frequences as a hash
         .to_a                     # [val, freq] pairs
         .sort_by { |val, freq| freq }
         .take(3)
         .map(&:first)
         .reduce(&:*)
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
