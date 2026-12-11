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
      region.map { |map| min_map_moves_to_shelter(map) }.sum
    end
      .reduce(&:*)
  end

  def do_part2(lines)
    regions = parse(lines)
    regions.map { |region| min_region_moves_to_shelter(region) }
           .reduce(&:*)
  end

  def min_map_moves_to_shelter(map)
    # [1, 1] is starting robot loc for all maps
    astar_path([map], [[1, 1]], [map.find('S')]).length
  end

  def min_region_moves_to_shelter(region)
    # [1, 1] is starting robot loc for all maps
    start_coords = []
    goal_coords = []
    region.map do |map|
      start_coords << [1, 1]
      goal_coords << map.find('S')
    end
    astar_path(region, start_coords, goal_coords).length
  end

  # More than a simple A* algorithm: maps, starts, and goals are all arrays
  # so that paths through each of the maps can be found simultaneously. This
  # implies that one map may reach its goal before the others, and may then
  # move away from it or stay there. As soon as all of the maps are at their
  # goals at the same time, we're done.
  def astar_path(maps, starts, goals, wall = '#')
    neighbor_deltas = [[-1, 0], [1, 0], [0, -1], [0, 1]]

    close_set = Set.new
    came_from = {}
    gscore = { starts => 0 }
    fscore = { starts => heuristic(starts, goals) }
    oheap = Heap.new { |a, b| fscore[a] > fscore[b] }
    oheap << starts

    while oheap.size > 0
      current = oheap.pop # a list of coords, one for each robot
      if current == goals
        data = []
        while came_from.keys.include?(current)
          data << current
          current = came_from[current]
        end
        return data
      end

      close_set.add(current)
      puts 'looping over neighbors' if $DEBUG
      neighbor_deltas.each do |dr, dc|
        # A single neighbor for each coord in current
        neighbors = current.map { |coord| [coord[0] + dr, coord[1] + dc] }

        # Make sure they are not all blocked. (Some robots can be moving
        # while others are blocked, but we don't want to enable the spot
        # where they are all blocked.)
        all_blocked = true
        maps.zip(neighbors).to_a.each_with_index do |map_and_neighbor, i|
          map, neighbor = *map_and_neighbor
          ch = map.at(neighbor[0], neighbor[1]) || '#'
          if ch == '#'
            neighbors[i] = current[i] # don't move
          else
            all_blocked = false
          end
        end
        next if all_blocked

        # For each that is blocked, set the corresponding "neighbors" entry
        # back to the current value --- the robot can't move.

        tentative_g_score = gscore[current] + heuristic(current, neighbors)
        gs = gscore.fetch(neighbors, 0)

        next if close_set.include?(neighbors) && tentative_g_score >= gs

        next unless tentative_g_score < gs || !oheap.to_a.include?(neighbors)

        came_from[neighbors] = current
        gscore[neighbors] = tentative_g_score
        fscore[neighbors] = tentative_g_score + heuristic(neighbors, goals)
        oheap << neighbors
      end
    end
    puts 'oheap.size == 0, no path found' if $DEBUG
    []
  end

  def manhattan_distance(a, b)
    (b[0] - a[0]).abs + (b[1] - a[1]).abs
  end

  # `a` and `b` are arrays of [row, col] coords.
  def heuristic(a, b)
    a.zip(b).map { |a, b| manhattan_distance(a, b) }.sum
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
