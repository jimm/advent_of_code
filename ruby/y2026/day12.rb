#!/usr/bin/env ruby
#
# Unfathomable Workshop

require_relative '../day'
require_relative '../map'

class Day12 < Day
  # Inspecting test and puzzle input data shows that all rooms have the same
  # size.
  class Room
    attr_reader :name, :recursive, :mundane

    def initialize(name, recurisve_map, mundane_map)
      @name = name
      @recursive = recurisve_map
      @mundane = mundane_map
    end
  end

  def do_part1(lines)
    rooms = parse(lines)
    r0 = rooms[rooms.keys.first]
    rooms.values.all? do |r|
      puts "comparing r0 #{r0.name} with r #{r.name}" if $DEBUG
      r.recursive.width == r0.recursive.width &&
        r.recursive.height == r0.recursive.height &&
        r.mundane.width == r0.mundane.width &&
        r.mundane.height == r0.mundane.height
    end
    # TODO
  end

  def do_part2(lines)
    # TODO
  end

  # Returns a map of rooms: key == name, value = Room.
  def parse(lines)
    rooms = {}
    until lines.empty?
      name = lines[0][6]
      lines.shift
      lines.shift

      map_end = lines.index('')
      recursive_map = Map.new(lines[...map_end])
      lines = lines[map_end + 1..]

      map_end = lines.index('')
      mundane_map = Map.new(map_end ? lines[...map_end] : lines)
      lines = map_end ? lines[map_end + 1..] : []

      rooms[name] = Room.new(name, recursive_map, mundane_map)

      lines.shift
    end
    rooms
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
