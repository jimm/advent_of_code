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
      self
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

    def rule_set_matches?(rule_set)
      4.times do |i|
        return false unless rule_set[i].nil? || send(rule_set[i])
      end
      true
    end

    def rel(dir, r = @row, c = @col)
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

    # direction must go in the given opposite direction

    def up_goes_down(r = @row, c = @col) = ['F', '7', '|'].include?(rel(:up, r, c))
    def down_goes_up(r = @row, c = @col) = ['L', 'J', '|'].include?(rel(:down, r, c))
    def left_goes_right(r = @row, c = @col) = ['F', 'L', '-'].include?(rel(:left, r, c))
    def right_goes_left(r = @row, c = @col) = ['7', 'J', '-'].include?(rel(:right, r, c))

    # direction is blocked from going in the opposite direction
    # (e.g. up_blocked_down means the up local can't go down)

    def up_blocked_down(r = @row, c = @col)
      [nil, 'L', 'J', '-', '#'].include?(rel(:up, r, c))
    end

    def down_blocked_up(r = @row, c = @col)
      [nil, 'F', '7', '-', '#'].include?(rel(:down, r, c))
    end

    def left_blocked_right(r = @row, c = @col)
      [nil, '7', 'J', '|', '#'].include?(rel(:left, r, c))
    end

    def right_blocked_left(r = @row, c = @col)
      [nil, 'F', 'L', '|', '#'].include?(rel(:right, r, c))
    end

    # direction can go in the opposition direction

    def up_allowed_down(r = @row, c = @col) = !up_blocked_down(r, c)
    def down_allowed_up(r = @row, c = @col) = !down_blocked_up(r, c)
    def left_allowed_right(r = @row, c = @col) = !left_blocked_right(r, c)
    def right_allowed_left(r = @row, c = @col) = !right_blocked_left(r, c)

    def up_is_horizontal = [nil, '-', 'L', 'J', '#'].include?(rel(:up))
    def down_is_horizontal = [nil, '-', 'F', '7', '#'].include?(rel(:down))
    def left_is_vertical = [nil, '|', '7', 'J', '#'].include?(rel(:left))
    def right_is_vertical = [nil, '|', 'F', 'L', '#'].include?(rel(:right))
  end

  def do_part1(lines)
    board = Board.new(lines)
    board.repair!
    board.print_time
  end

  def do_part2(lines)
    # TODO
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
