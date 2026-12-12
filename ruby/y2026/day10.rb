#!/usr/bin/env ruby
#
# Icy Expanse
#
# Requires the `rb_heap` gem: https://github.com/florian/rb_heap

require 'rb_heap'
require_relative '../astar'
require_relative '../day'
require_relative '../map'

class Day10 < Day
  ROBOT_START = Point.new(1, 1) # The starting robot loc for all maps
  CLEAR_CELLS = ['.', '@', 'S']

  def do_part1(lines)
    regions = parse(lines)
    regions.map do |region|
      region.map { |map| min_map_moves_to_shelter(map) }.sum
    end
      .reduce(&:*)
  end

  def do_part2(lines)
    regions = parse(lines)
    regions.map do |region|
      min_region_moves_to_shelter(region)
        .tap { puts "region min moves = #{it}" if $DEBUG }
    end
      .reduce(&:*)
  end

  def min_map_moves_to_shelter(map)
    astar_path(map, ROBOT_START, Point.new(*map.find('S')), clear_cells: CLEAR_CELLS)
      .length
  end

  def region_heuristic(maps, as, bs)
  end

  def min_region_moves_to_shelter(region)
    # [1, 1] is starting robot loc for all maps
    start_coords = []
    goal_coords = []
    start_point = ROBOT_START
    region.map do |map|
      start_coords << start_point
      goal_coords << Point.new(*map.find('S'))
    end
    astar_path(
      region,
      start_coords,
      goal_coords,
      heuristic_func: ->(as, bs) { as.zip(bs).map { |a, b| a.manhattan_distance(b) }.max },
      neighbor_func: lambda do |ps, delta|
        # Only move those that can move, those that can't stay put
        region.zip(ps).map do |m, p|
          neighbor = p + delta
          ch = m.at(neighbor.row, neighbor.col)
          CLEAR_CELLS.include?(ch) ? neighbor : p
        end
      end,
      clear_func: lambda do |region, ps|
        region.zip(ps).any? { |map, p| CLEAR_CELLS.include?(map.at(p.row, p.col)) }
      end
    )
      .length
  end

  # Returns an array of regions, each of which is an array of Maps.
  def parse(lines)
    lines << '' unless lines.last == ''
    regions = []
    until lines.empty?
      region_end = lines.index('')
      regions << region_maps(lines[...region_end])
      lines = lines[region_end + 1..]
    end
    regions
  end

  # Returns an array of maps. The lines define a region, which is actually N
  # maps each with a robot, separated by a horizontal walls. In fact, since
  # each robot is at [1, 1] within each map we don't even have to detect the
  # walls; just find the robots in row 1.
  def region_maps(lines)
    maps = []
    robot_locs = []
    lines[1].chars.each_with_index { |ch, i| robot_locs << i if ch == '@' }
    robot_locs.each_with_index do |ri, i|
      start_i = ri - 1
      end_i = i < robot_locs.length - 1 ? robot_locs[i + 1] - 1 : -1
      map_lines = lines.map { |line| line[start_i..end_i] }
      maps << Map.new(map_lines)
    end
    maps
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
