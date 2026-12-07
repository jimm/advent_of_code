#!/usr/bin/env ruby
#
# Lava Flows

require_relative '../day'

class Day07 < Day
  class Instruction
    attr_reader :name, :action, :args

    def initialize(name, action, args)
      @name = name
      @action = action
      @args = args
    end

    def to_s
      "Instruction[#{name}, :#{action}, args=#{args.inspect}]"
    end

    def inspect
      to_s
    end
  end

  def do_part1(lines)
    do_part(lines, 'SHOVEL')
  end

  def do_part2(lines)
    no_tests
    # Wrong; there is no X instruction (though X is referenced)
    do_part(lines, 'X')
  end

  def do_part(lines, goal)
    instructions = parse(lines)
    shovel_instruction = instructions[goal]
    x, y = resolve(instructions, shovel_instruction)
    "#{x}#{@testing ? ';' : ','}#{y}"
  end

  def resolve(instructions, instruction)
    puts "resolving #{instruction}" if $DEBUG
    result = case instruction.action
             when :at
               instruction.args
             when :from
               other_loc = resolve(instructions, instructions[instruction.args.last])
               [other_loc[0] + instruction.args[0],
                other_loc[1] + instruction.args[1]]
             when :between
               loc0 = resolve(instructions, instructions[instruction.args[0]])
               loc1 = resolve(instructions, instructions[instruction.args[1]])
               [loc0[0] + (loc1[0] - loc0[0]) / 2,
                loc0[1] + (loc1[1] - loc0[1]) / 2]
             end
    puts "  #{instruction} resolved to #{result}" if $DEBUG
    result
  end

  def parse(lines)
    instructions = {}
    lines.each do |line|
      words = line.split(' ')
      name = words[0]
      instructions[name] = if words[2] == 'at'
                             coords = words[3].split(',').map(&:to_i)
                             Instruction.new(name, :at, coords)
                           elsif words[2] == 'between'
                             a = words[3]
                             b = words[5]
                             Instruction.new(name, :between, [a, b])
                           elsif words[3] == 'from'
                             coords = words[2].split(',').map(&:to_i)
                             from = words[4]
                             Instruction.new(name, :from, coords + [from])
                           else
                             raise "unknown instruction format: #{line}"
                           end
    end
    instructions
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
