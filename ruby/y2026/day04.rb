#!/usr/bin/env ruby
#
# Perilous Pier

require_relative '../day'

class Day04 < Day
  COLORS = %w[r o y g b v]
  MISSING = '?'

  def do_part1(barcodes)
    barcodes.map { |bc| barcode_min_repair_count(bc) }.sum
  end

  def do_part2(lines)
    barcode_min_repair_count(lines.join)
  end

  def barcode_min_repair_count(barcode)
    1.upto(barcode.length) do |len|
      return len if len_repeats?(barcode, len)
    end
  end

  def len_repeats?(barcode, len)
    filled_in = Array.new(len, MISSING)
    barcode.chars.each_slice(len) do |chunk|
      chunk.each_with_index do |color, i|
        if filled_in[i] == '?'
          filled_in[i] = color
        elsif color != filled_in[i] && color != '?'
          return false
        end
      end
    end
    true
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
