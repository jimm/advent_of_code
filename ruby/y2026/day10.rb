#!/usr/bin/env ruby
#
# Icy Expanse

require_relative '../day'

class Day10 < Day
  def do_part1(lines)
    regions = parse(lines)
    regions.map { min_robot_shelter_moves(it) }.reduce(&:*)
  end

  def do_part2(lines)
    # TODO
  end

  def min_robot_shelter_moves(region)
    region_maps(region)
  end

  # Each of the regions is actually N maps with a robot, separated by a
  # horizontal walls. In fact, since each robot is at [1, 1] within each map
  # we don't even have to detect the walls; just find the robots in row 1.
  def region_maps(region)
  end

  def parse(lines)
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
