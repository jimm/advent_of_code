#!/usr/bin/env ruby
#
# Peaceful Parlor

require_relative '../day'
require_relative '../map'

class Day09 < Day
  # Lists of up, down, left, right predicate funcs; lists are OR'd together
  # and if any set matches then it's that character.
  DETERMINING_RULES = {
    'F' => [%i[up_blocked_down down_allowed_up left_blocked_right right_allowed_left],
            [nil, :down_goes_up, nil, :right_goes_left]],
    '7' => [%i[up_blocked_down down_allowed_up left_allowed_right right_blocked_left],
            [nil, :down_goes_up, :left_goes_right, nil]],
    'L' => [%i[up_allowed_down down_blocked_up left_blocked_right right_allowed_left],
            [:up_goes_down, nil, nil, :right_goes_left]],
    'J' => [%i[up_allowed_down down_blocked_up left_allowed_right right_blocked_left],
            [:up_goes_down, nil, :left_goes_right, nil]],
    '-' => [[nil, nil, :left_goes_right, :right_goes_left],
            [nil, nil, :left_goes_right, :right_goes_left]],
    '|' => [[:up_goes_down, :down_goes_up, nil, nil],
            [:down_goes_up, :up_goes_down, nil, nil]]
  }

  # Maps traces to their connections
  CONNS_WITHOUT_DOTS = {
    'F' => %i[down right],
    '7' => %i[down left],
    'L' => %i[up right],
    'J' => %i[up left],
    '-' => %i[left right],
    '|' => %i[up down],
    '.' => [],
    '#' => []
  }
  CONNS = CONNS_WITHOUT_DOTS.dup
  CONNS['.'] = %i[up down left right] # not a trace yet; potential outputs

  # Maps incoming traces (up, down, left, right of current position) to what
  # must go there. True means there must be an incoming conn from that
  # direction, false means there must not be one.
  INCOMING_BECOMES = {
    [false, true, false, true] => 'F',
    [false, true, true, false] => '7',
    [true, false, false, true] => 'L',
    [true, false, true, false] => 'J',
    [false, false, true, true] => '-',
    [true, true, false, false] => '|'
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
      puts 'deduce_missing_traces' if $DEBUG
      # We can't modify the board as we go because that changes the
      # deductions incorrectly. Save deduced char and locs so we can set
      # them later.
      deduced = []
      each do |r, c, ch|
        next unless ch == '.'

        # Find traces up, down, left, and right of curr board loc
        up_down_left_right = [at(r - 1, c), at(r + 1, c), at(r, c - 1), at(r, c + 1)]
        puts "  at(#{r}, #{c}) = #{ch}" if $DEBUG
        DETERMINING_RULES.each do |trace, rule_sets|
          if rule_sets.any? { |rule_set| rule_set_matches?(rule_set, up_down_left_right) }
            deduced << [r, c, trace]
            break
          end
        end
      end
      deduced.each { set(*it) }
      puts '  after deduce_missing_traces, board =' if $DEBUG
      puts self if $DEBUG
      deduced.length
    end

    def rule_set_matches?(rule_set, up_down_left_right)
      4.times do |i|
        return false unless rule_set[i].nil? || send(rule_set[i], up_down_left_right[i])
      end
      puts "  match: up_down_left_right = #{up_down_left_right}, rule_set = #{rule_set}" if $DEBUG
      true
    end

    # direction must go in the given opposite direction
    def up_goes_down(trace) = ['F', '7', '|'].include?(trace)
    def down_goes_up(trace) = ['L', 'J', '|'].include?(trace)
    def left_goes_right(trace) = ['F', 'L', '-'].include?(trace)
    def right_goes_left(trace) = ['7', 'J', '-'].include?(trace)

    # direction is blocked from going in the opposite direction (up blocked
    # means the up trace can't go down)
    def up_blocked_down(trace) = [nil, 'L', 'J', '-', '#'].include?(trace)
    def down_blocked_up(trace) = [nil, 'F', '7', '-', '#'].include?(trace)
    def left_blocked_right(trace) = [nil, '7', 'J', '|', '#'].include?(trace)
    def right_blocked_left(trace) = [nil, 'F', 'L', '|', '#'].include?(trace)

    # direction can go in the opposition direction
    def up_allowed_down(trace) = up_goes_down(trace) || trace == '.'
    def down_allowed_up(trace) = down_goes_up(trace) || trace == '.'
    def left_allowed_right(trace) = left_goes_right(trace) || trace == '.'
    def right_allowed_left(trace) = right_goes_left(trace) || trace == '.'
  end

  def do_part1(lines)
    puts if $DEBUG
    puts '==== start ====' if $DEBUG
    board = Board.new(lines)
    puts board

    board.repair!
    puts '==== repaired ====' if $DEBUG
    puts board

    print_time = board.print_time
    puts "print_time = #{print_time}" if $DEBUG
    print_time
  end

  def do_part2(lines)
    # TODO
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
