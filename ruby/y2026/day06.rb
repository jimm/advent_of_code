#!/usr/bin/env ruby
#
# Obscured Airfield

require_relative '../day'
require_relative '../map'

class Day06 < Day
  def do_part1(lines)
    @conns = parse_connections(lines)
    grid = build_grid
    grid_middle(grid)
  end

  def do_part2(lines)
    # TODO
  end

  # Returns a hash whose keys are nodes and values are arrays of other nodes
  # that connect to it. Both directions are represented, so if 1 => [2],
  # then the hash will also contain 2 => [1].
  #
  # Nodes are converted to ints. Not sure if that's necessary or not.
  def parse_connections(lines)
    lines.each_with_object(Hash.new { |k, v| k[v] = [] }) do |line, conns|
      node, others = line.split('-')
      node = node.to_i
      others.split(',').map(&:to_i).each do |other|
        conns[node] << other
        conns[other] << node
      end
    end
  end

  def grid_middle(grid)
    grid.at(grid.height / 2, grid.width / 2)
  end

  def build_grid
    # Find any corner
    corner = @conns.keys.detect { |node| corner?(node) }

    # Get either side extending this corner; we'll make it the top row.
    row = find_side(corner)
    len = row.length

    # Create grid and fill in top row
    grid = Map.from_size(len, len)
    row.each_with_index { |n, i| grid.set(0, i, n) }

    # Fill in the rest of the rows
    1.upto(len - 1) do |row_index|
      fill_in_row(row_index, grid)
    end
    grid
  end

  # Returns one side
  def find_side(corner)
    side = [corner]
    node = @conns[corner].first
    until corner?(node)
      side << node
      # Node will only have 2 (corner) or 3 (edge) nodes. "Brute force" it:
      node = @conns[node].detect { |n| corner_or_edge?(n) && !side.include?(n) }
    end
    side << node
  end

  def fill_in_row(row_index, grid)
    above_left_edge = node_above(grid, row_index, 0)
    above_next = node_above(grid, row_index, 1)
    left_node = @conns[above_left_edge].detect do |n|
      corner_or_edge?(n) && n != node_above(grid, row_index - 1, 0) && n != above_next
    end
    grid.set(row_index, 0, left_node)
    1.upto(grid.width - 1) do |col|
      above_node = node_above(grid, row_index, col)
      # find the node that both above and left connect to that isn't already used
      node = (@conns[above_node] & @conns[left_node]).detect { |n| n != grid.at(row_index - 1, col - 1) }
      grid.set(row_index, col, node)
      left_node = node
    end
  end

  def node_above(grid, r, c)
    grid.at(r - 1, c)
  end

  def corner?(node)
    @conns[node].length == 2
  end

  def corner_or_edge?(node)
    len = @conns[node].length
    [2, 3].include?(len)
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
