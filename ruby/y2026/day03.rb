#!/usr/bin/env ruby
#
# Foggy Forest

require_relative '../day'
require_relative '../map'

class Day03 < Day
  def do_part1(lines)
    do_part(lines) { |map, row, col| count_squares_at(map, row, col) }
  end

  def do_part2(lines)
    do_part(lines) { |map, row, col| count_rotated_squares_at(map, row, col) }
  end

  # Takes a square-counting block that gets passed [map, row, col]
  def do_part(lines)
    map = Map.new(lines)
    num_squares = 0
    0.upto(map.height - 2) do |row|
      0.upto(map.width - 2) do |col|
        num_squares += yield [map, row, col]
      end
    end
    num_squares
  end

  def count_squares_at(map, row, col)
    return 0 if map.at(row, col) != '#'

    r = row + 1
    c = col + 1
    num_squares = 0
    while r < map.height && c < map.width
      num_squares += 1 if map.at(row, c) == '#' && map.at(r, col) == '#' && map.at(r, c) == '#'
      r += 1
      c += 1
    end
    num_squares
  end

  def count_rotated_squares_at(map, row, col)
    return 0 if map.at(row, col) != '#'

    num_squares = 0
    row.upto(map.height - 1) do |r|
      (col + 1).upto(map.width - 1) do |c|
        num_squares += 1 if rotated_square_at?(map, row, col, r, c)
      end
    end
    num_squares
  end

  # [r0, c0] is the upper left corner. [r1, c1] is the rotated upper right
  # corner.
  def rotated_square_at?(map, r0, c0, r1, c1)
    return nil unless map.at(r1, c1) == '#'

    dx = c1 - c0
    dy = r1 - r0
    # now look for the other two rotated corners
    r2 = r1 + dx
    c2 = c1 - dy
    r3 = r2 - dy
    c3 = c2 - dx
    map.at(r2, c2) == '#' && map.at(r3, c3) == '#'
  end

  def sorted_points(p0, p1, p2, p3)
    # Sort value really doesn't matter as long as it's deterministic.
    [p0, p1, p2, p3].sort_by { |a, b| (a[0] <=> b[0]) * 100 + (a[1] <=> b[1]) }
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
