#!/usr/bin/env ruby
#
# Unfathomable Workshop

require_relative '../astar'
require_relative '../day'
require_relative '../map'
require_relative '../point'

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
      @routes = find_route_lengths
    end

    # For each pair of entrances a and b, determine A* distance between them
    # and store it twice in a dict: [a,b] and [b,a].
    def find_route_lengths
      half = (@width + 1) / 2 - 1
      entrances = {
        n: Point.new(0, half),
        s: Point.new(@height - 1, half),
        e: Point.new(half, @width - 1),
        w: Point.new(half, 0)
      }
      if $DEBUG
        # Proove that we've found all entrances.
        %i[n s e w].each do |dir|
          raise 'oops' unless @mundane.at(*entrances[dir].to_map_a) == '.'
        end
      end
      routes = {}
      %i[n s e w].combination(2) do |a, b|
        len = astar_path(@mundane, entrances[a], entrances[b]).length
        if len > 0
          routes[[a, b]] = len
          routes[[b, a]] = len
        end
      end
      puts "#{@name} routes = #{routes}" if $DEBUG
      routes
    end
  end

  def do_part1(lines)
    rooms, height, width = parse(lines)
    # expanded = Room.expand(rooms['T'].recursive, height, width, rooms)
    # deployed = Room.deploy(expanded, height, width, rooms)
    deployed = Room.deploy(rooms['T'].recursive, height, width, rooms)
    puts deployed

    starts = find_starts(deployed)
    goals = find_goals(deployed)
    lens = []
    starts.each do |s|
      goals.each do |g|
        lens << astar_path(deployed, s, g).length
      end
    end
    lens.reject(&:zero?).min
  end

  def do_part2(lines)
    # TODO
  end

  def find_starts(map)
    starts = []
    map.rows.each_with_index do |row, i|
      starts << Point.new(i, 0) if row[0] == '.'
    end
    starts
  end

  def find_goals(map)
    goals = []
    col = map.width - 1
    map.rows.each_with_index do |row, i|
      goals << Point.new(i, col) if row[col] == '.'
    end
    goals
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
