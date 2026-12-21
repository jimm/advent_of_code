#!/usr/bin/env ruby
#
# Unfathomable Workshop

require_relative '../day'
require_relative '../map'

# Assumes that all recursive and mundane maps are the same size. This is
# confirmed for the test data and my puzzle data.
class Day12 < Day
  # Inspecting test and puzzle input data shows that all rooms have the same
  # size.
  class Room
    attr_reader :name, :recursive, :mundane

    def self.expand(map, height, width, rooms)
      _embiggen(map, :recursive, height, width, rooms)
    end

    def self.deploy(map, height, width, rooms)
      _embiggen(map, :mundane, height, width, rooms)
    end

    def self._embiggen(map, source_sym, height, width, rooms)
      result = Map.from_size(height * map.height, width * map.width)
      map.each do |row, col, name|
        room = rooms[name]
        r = row * height
        height.times do |ir|
          c = col * width
          width.times do |ic|
            result.set(r + ir, c + ic, room.send(source_sym).at(ir, ic))
          end
        end
      end
      result
    end

    def initialize(name, recurisve_map, mundane_map)
      @name = name
      @recursive = recurisve_map
      @mundane = mundane_map
      # Optimization
      @width = mundane_map.width
      @height = mundane_map.height
      @expanded = {} # key = level, value = expansion at that level
    end
  end

  def do_part1(lines)
    rooms, height, width = parse(lines)
    expanded = Room.expand(rooms['T'].recursive, height, width, rooms)
    puts expanded if $DEBUG
    deployed = Room.deploy(expanded, height, width, rooms)
    puts deployed if $DEBUG
  end

  def do_part2(lines)
    # TODO
  end

  # Returns a map of rooms: key == name, value = Room.
  def parse(lines)
    rooms = {}
    height = width = nil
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

      # All rooms have the same height and width
      if height.nil?
        height = rooms[name].recursive.height
        width = rooms[name].recursive.width
      end

      lines.shift
    end
    [rooms, height, width]
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
