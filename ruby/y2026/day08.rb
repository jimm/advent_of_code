#!/usr/bin/env ruby
#
# Word Pass

require_relative '../day'

class Day08 < Day
  def do_part1(lines)
    seed, start, len = parse(lines)
    s = build_string(seed, start, len)
    s[start - 1, len]
  end

  def do_part2(lines)
    seed, start, len = parse(lines)
    start += 100_000_000_000_000
    s = build_string(seed, start, len)
    s[start - 1, len]
  end

  def build_string(seed, start, len)
    s = seed
    n = 1
    while s.length < start + len
      s += s[n - 1, n].reverse
      puts s if $DEBUG
      n += 1
    end
    s
  end

  def parse(lines)
    seed, start, len = nil
    lines.each do |line|
      parts = line.split(':')
      case parts[0]
      when 'Seed'
        seed = parts[1][1..]
      when 'Password start'
        start = parts[1][1..].to_i
      when 'Password length'
        len = parts[1][1..].to_i
      end
    end
    [seed, start, len]
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
