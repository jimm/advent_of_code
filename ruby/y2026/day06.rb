#!/usr/bin/env ruby
#
# Obscured Airfield

require_relative '../day'
require_relative '../map'

class Day06 < Day
  FIXED_COORDS = [[47, 30], [29, 59], [56, 35]]
  LIGHT_TO_FIND = 2026
  TEST_FIXED_COORDS = [[11, 20], [10, 22], [12, 20]]
  TEST_LIGHT_TO_FIND = 7

  def do_part1(lines)
    @conns = parse_connections(lines)
    grid = build_grid
    grid_middle(grid)
  end

  def do_part2(lines)
    @conns = parse_connections(lines)
    grid = build_grid

    fixed_coords = @testing ? TEST_FIXED_COORDS : FIXED_COORDS
    light_to_find = @testing ? TEST_LIGHT_TO_FIND : LIGHT_TO_FIND

    # Get the coords of values 1, 2, 3, and the one we want to find
    four_coords = 1.upto(3).map { |n| grid.find(n) }
    four_coords << grid.find(light_to_find)

    transforms = %i[rot rot rot flip rot rot rot]
    until three_coords_in_correct_place?(four_coords, fixed_coords)
      raise 'error: orientation not found after all transforms made' if transforms.empty?

      action = transforms.first
      four_coords = if action == :rot
                      rotate_coords(grid, four_coords)
                    else
                      flip_coords(grid, four_coords)
                    end
      transforms = transforms[1..]
    end

    # We now have the three coords of 1, 2, 3 in the correct relative
    # positions. The node to find has also been rotated/flipped along with
    # them. Find the delta between set and existing of any one of 1,2,3 and
    # that's how we have to move the loc of the node to find.
    drow = fixed_coords[0][0] - four_coords[0][0]
    dcol = fixed_coords[0][1] - four_coords[0][1]
    loc = four_coords.last
    "#{loc[0] + drow}#{@testing ? ';' : ','}#{loc[1] + dcol}"
  end

  # Returns true if the first three of the four coords are in the correct
  # place relative to each other.
  def three_coords_in_correct_place?(four_coords, fixed_coords)
    # Find the delta between each loc and its set loc. If they're all the
    # same, we have the correct orientation.
    delta_coords = Set.new(
      four_coords[...3].zip(fixed_coords).map do |loc, set_loc|
        [set_loc[0] - loc[0], set_loc[1] - loc[1]]
      end
    )
    delta_coords.size == 1
  end

  def rotate_coords(grid, coords)
    coords.map do |row, col|
      [col, grid.width - row - 1]
    end
  end

  def flip_coords(grid, coords)
    coords.map do |row, col|
      new_row = grid.height - row
      [new_row, col]
    end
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
