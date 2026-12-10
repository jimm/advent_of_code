#!/usr/bin/env ruby
#
# Peaceful Parlor

require_relative '../day'
require_relative '../map'

class Day09 < Day
  # Lists of predicate funcs; lists' results are OR'd together and if any
  # set matches then it's that trace.
  DETERMINING_RULES = {
    'F' => [%i[up_blocked_down down_allowed_up left_blocked_right right_allowed_left],
            %i[down_goes_up right_goes_left]],
    '7' => [%i[up_blocked_down down_allowed_up left_allowed_right right_blocked_left],
            %i[down_goes_up left_goes_right]],
    'L' => [%i[up_allowed_down down_blocked_up left_blocked_right right_allowed_left],
            %i[up_goes_down right_goes_left]],
    'J' => [%i[up_allowed_down down_blocked_up left_allowed_right right_blocked_left],
            %i[up_goes_down left_goes_right]],
    '-' => [%i[left_goes_right right_goes_left],
            %i[up_blocked_down down_blocked_up left_goes_right right_allowed_left],
            %i[up_blocked_down down_blocked_up left_allowed_right right_goes_left],
            %i[up_is_horizontal down_is_horizontal]],
    '|' => [%i[up_goes_down down_goes_up],
            %i[up_goes_down down_allowed_up left_blocked_right right_blocked_left],
            %i[up_allowed_down down_goes_up left_blocked_right right_blocked_left],
            %i[left_is_vertical right_is_vertical]]
  }

  # List of predicate funcs to determine if current loc can be a char.
  POSSIBLE_RULES = {
    'F' => [%i[right_allowed_left down_allowed_up left_blocked_right up_blocked_down]],
    '7' => [%i[left_allowed_right down_allowed_up right_blocked_left up_blocked_down]],
    'L' => [%i[up_allowed_down right_allowed_left down_blocked_up left_blocked_right]],
    'J' => [%i[up_allowed_down left_allowed_right down_blocked_up right_blocked_left]],
    '-' => [%i[left_allowed_right right_allowed_left]],
    '|' => [%i[up_allowed_down down_allowed_up]]
  }

  PRINT_TIMES = {
    '|' => 2,
    '-' => 3,
    'F' => 5,
    '7' => 7,
    'L' => 11,
    'J' => 13
  }

  class Board < Map
    def repair!
      num_deduced = 99
      num_deduced = deduce_missing_traces while num_deduced > 0
    end

    def fill_in!
      puts "filling in, board =" if $DEBUG
      puts self if $DEBUG
      missing_coords = Set.new(find_all('.'))
      puts "missing_coords = #{missing_coords.inspect}" if $DEBUG
      return if missing_coords.empty?
      coord = missing_coords.first
      missing_coords.delete(coord)
      do_fill_in(coord, possible_traces_at(coord), missing_coords)
    end

    def print_time
      sum = 0
      each do |r, c, ch|
        base_time = PRINT_TIMES[ch]
        sum += base_time * (1 + r + c * 1000) if base_time
      end
      sum
    end

    # FIXME: can't just use clear paths
    def deduce_missing_traces
      # We can't modify the board as we go because that changes the
      # deductions incorrectly. Save deduced char and locs so we can set
      # them later.
      deduced = []
      each do |r, c, ch|
        next unless ch == '.'

        @row = r
        @col = c
        DETERMINING_RULES.each do |trace, rule_sets|
          if rule_sets.any? { |rule_set| rule_set_matches?(rule_set) }
            deduced << [r, c, trace]
            break
          end
        end
      end
      deduced.each { set(*it) }
      deduced.length
    end

    def rule_set_matches?(rule_set, r=@row, c=@col)
      4.times do |i|
        return false unless rule_set[i].nil? || send(rule_set[i], r, c)
      end
      true
    end

    def do_fill_in(coord, possibilities, missing_coords)
      return if missing_coords.empty?

      r, c = *coord
      puts "do_fill_in r = #{r}, c = #{c}" if $DEBUG
      possibilities.each do |trace|
        puts "  poss = #{trace}, r = #{r}, c = #{c}" if $DEBUG
        set(r, c, trace)
        [-1, 1].each do |dr|
          [-1, 1].each do |dc|
            puts "  dr = #{dr}, dc = #{dc}" if $DEBUG
            next unless at(r + dr, c + dc) == '.'

            next_coord = find_missing_around(r, c).first
            next_coord ||= missing_coords.first
            if next_coord
              missing_coords.delete(next_coord)

              do_fill_in(next_coord, possible_traces_at(next_coord), missing_coords)
              missing_coords.add(coord)
            end
          end
        end
      end
    end

    # Returns a list of legal traces for @row, @col.
    def possible_traces_at(coord)
      POSSIBLE_RULES
        .map do |trace, rule_sets|
        rule_sets.any? { |rule_set| rule_set_matches?(rule_set, *coord) } ? trace : nil
      end
        .compact
        .tap { |xs| puts "possible traces at #{coord} = #{xs}" if $DEBUG }
    end

    def find_missing_around(r, c)
      [[-1, 0], [1, 0], [0, -1], [0, 1]]
        .select { |dr, dc| at(r+dr, c+dc) == '.' }
        .map { |dr, dc| [r + dr, c + dc] }
    end

    def rel(dir, r, c)
      case dir
      when :up then at(r - 1, c)
      when :down then at(r + 1, c)
      when :left then at(r, c - 1)
      when :right then at(r, c + 1)
      when :nw then at(r - 1, c - 1)
      when :ne then at(r - 1, c + 1)
      when :sw then at(r + 1, c - 1)
      when :se then at(r + 1, c + 1)
      end
    end

    def find_all(ch)
      coords = []
      each { |ir, ic, val| coords << [ir, ic] if val == ch }
      coords
    end

    # direction must go in the given opposite direction

    def up_goes_down(r, c) = ['F', '7', '|'].include?(rel(:up, r, c))
    def down_goes_up(r, c) = ['L', 'J', '|'].include?(rel(:down, r, c))
    def left_goes_right(r, c) = ['F', 'L', '-'].include?(rel(:left, r, c))
    def right_goes_left(r, c) = ['7', 'J', '-'].include?(rel(:right, r, c))

    # direction is blocked from going in the opposite direction
    # (e.g. up_blocked_down means the up local can't go down)

    def up_blocked_down(r, c)
      [nil, 'L', 'J', '-', '#'].include?(rel(:up, r, c))
    end

    def down_blocked_up(r, c)
      [nil, 'F', '7', '-', '#'].include?(rel(:down, r, c))
    end

    def left_blocked_right(r, c)
      [nil, '7', 'J', '|', '#'].include?(rel(:left, r, c))
    end

    def right_blocked_left(r, c)
      [nil, 'F', 'L', '|', '#'].include?(rel(:right, r, c))
    end

    # direction can go in the opposition direction

    def up_allowed_down(r, c) = !up_blocked_down(r, c)
    def down_allowed_up(r, c) = !down_blocked_up(r, c)
    def left_allowed_right(r, c) = !left_blocked_right(r, c)
    def right_allowed_left(r, c) = !right_blocked_left(r, c)

    def up_is_horizontal(r, c) = [nil, '-', 'L', 'J', '#'].include?(rel(:up, r, c))
    def down_is_horizontal(r, c) = [nil, '-', 'F', '7', '#'].include?(rel(:down, r, c))
    def left_is_vertical(r, c) = [nil, '|', '7', 'J', '#'].include?(rel(:left, r, c))
    def right_is_vertical(r, c) = [nil, '|', 'F', 'L', '#'].include?(rel(:right, r, c))
  end

  def do_part1(lines)
    board = Board.new(lines)
    board.repair!
    board.print_time
  end

  def do_part2(lines)
    puts "DO_PART2" if $DEBUG
    board = Board.new(lines)
    board.repair!
    board.fill_in!
    puts board if $DEBUG
    board.print_time
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
