#!/usr/bin/env ruby
#
# Rhythmic Factory

require_relative '../day'

class Day05 < Day
  def do_part1(lines)
    buttons = parse_buttons(lines[0])
    nums = Set.new
    press_buttons_n_times(nums, 0, buttons, 3)
    nums.sum
  end

  def do_part2(lines)
    buttons = parse_buttons(lines[0])
    nums = Set.new
    press_buttons_until_max(nums, buttons)
    nums.sum
  end

  def press_buttons_n_times(nums, n, buttons, num_presses)
    return if num_presses == 0

    buttons.each do |b|
      x = b.call(n)
      nums.add(x)
      press_buttons_n_times(nums, x, buttons, num_presses - 1)
    end
  end

  def press_buttons_until_max(nums, buttons)
    stack = [0]
    until stack.empty?
      n = stack.pop
      buttons.each do |b|
        x = b.call(n)
        if x < 10_000 && !nums.include?(x)
          nums.add(x)
          stack << x
        end
      end
    end
  end

  def substitute(n, from, to)
    n.to_s.gsub(from, to).to_i
  end

  def parse_buttons(line)
    line.split(' ').map { |txt| txt[1...-1] }.map do |txt|
      button_to_lambda(txt)
    end
  end

  def button_to_lambda(txt)
    case txt
    when 'oct'
      ->(n) { ('%o' % n).to_i }
    when 'bksp'
      ->(n) { n / 10 }
    when %r{/(\d+)}
      ->(n) { n / ::Regexp.last_match(1).to_i }
    when /\*(\d+)/
      ->(n) { n * ::Regexp.last_match(1).to_i }
    when /(\d+)->(\d+)/
      ->(n) { substitute(n, ::Regexp.last_match(1), ::Regexp.last_match(2)) }
    else
      ->(n) { n * 10 + txt.to_i }
    end
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
