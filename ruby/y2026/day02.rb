#!/usr/bin/env ruby
#
# Fulminating Farmland

require_relative '../day'

class Day02 < Day
  PATTERN = 'roygbv'
  MODULO = 6

  def do_part1(lines)
    # Convert program to array of modulo vals (r == 0, o == 1, ...)
    program = lines[0].chars.map { |ch| PATTERN.index(ch) }

    dist = 0
    curr_modulo = 0
    program.each do |m|
      if m == curr_modulo
        dist += MODULO
      else
        next_dist = m - curr_modulo
        next_dist += MODULO if next_dist < 0
        dist += next_dist
        curr_modulo = m
      end
    end
    dist
  end

  def do_part2(lines)
    # Convert program to array of modulo vals (r == 0, o == 1, ...)
    program = lines[0].chars.map { |ch| PATTERN.index(ch) }

    modulo_freqs = program.tally

    # At every step, try to stay on the same color (the same modulo).
    dist = 0
    curr_modulo = 0
    until modulo_freqs.empty?
      # Find the color (modulo) that takes us the farthest
      freq = modulo_freqs[curr_modulo]
      new_modulo = curr_modulo
      while freq.nil?
        new_modulo -= 1
        new_modulo += MODULO if new_modulo < 0
        raise 'oops, went full circle' if new_modulo == curr_modulo

        freq = modulo_freqs[new_modulo]
      end

      # The first step might not == MODULO
      next_dist = new_modulo - curr_modulo
      next_dist += MODULO if next_dist <= 0
      dist += next_dist
      curr_modulo = new_modulo

      # The remaining steps for the same color are MODULO (which will
      # therefore take us the farthest)
      dist += (freq - 1) * MODULO
      modulo_freqs.delete(curr_modulo)
    end
    dist
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
