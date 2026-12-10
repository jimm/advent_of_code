#!/usr/bin/env ruby
#
# Icy Expanse
#
# Requires the `rb_heap` gem: https://github.com/florian/rb_heap

require 'rb_heap'
require_relative '../day'
require_relative '../map'

class Day10 < Day
  def do_part1(lines)
    regions = parse(lines)
    regions.map do |region|
      region.map { |map| min_robot_shelter_moves(map) }.sum
    end
      .reduce(&:*)
  end

  def do_part2(lines)
    # TODO
  end

  def min_robot_shelter_moves(map)
    # [1, 1] is starting robot loc for all maps
    astar_path(map, [1, 1], map.find('S')).length
  end

  def astar_path(map, start, goal)
    puts "astar_path start = #{start}, goal = #{goal}" if $DEBUG
    neighbor_deltas = [[-1, 0], [1, 0], [0, -1], [0, 1]]

    close_set = Set.new
    came_from = {}
    gscore = { start => 0 }
    fscore = { start => heuristic(start, goal) }
    oheap = Heap.new { |a, b| fscore[a] < fscore[b] }
    oheap << start

    while oheap.size > 0
      current = oheap.pop
      puts "current = #{current}" if $DEBUG
      if current == goal
        puts "current #{current} == goal, came_from = #{came_from}" if $DEBUG
        data = []
        while came_from.keys.include?(current)
          data << current
          current = came_from[current]
        end
        return data
      end

      close_set.add(current)
      neighbor_deltas.each do |dr, dc|
        neighbor = [current[0] + dr, current[1] + dc]
        tentative_g_score = gscore[current] + heuristic(current, neighbor)
        next unless map.at(*neighbor) == '.'

        gs = gscore.fetch(neighbor, 0)

        next if close_set.include?(neighbor) && tentative_g_score >= gs

        next unless tentative_g_score < gs || !oheap.to_a.include?(neighbor)

        came_from[neighbor] = current
        gscore[neighbor] = tentative_g_score
        fscore[neighbor] = tentative_g_score + heuristic(neighbor, goal)
        oheap << neighbor
      end
    end
    puts 'oheap.size == 0' if $DEBUG
  end

  def heuristic(a, b)
    # Manhattan distance
    (b[0] - a[0]).abs + (b[1] - a[1]).abs
  end

  def neighbors(map, loc)
  end

  # Returns an array of regions, each of which is an array of Maps.
  def parse(lines)
    regions = []
    region_end = lines.index('')
    while region_end
      regions << region_maps(lines[...region_end])
      region_end = lines.index('')
      lines = lines[region_end + 1..] if region_end
    end
    regions << region_maps(lines)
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
