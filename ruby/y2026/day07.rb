#!/usr/bin/env ruby
#
# Lava Flows

# FIXME: a name can have more than one instruction!

require_relative '../day'

class Day07 < Day
  class Instruction
    # state = :unresolved, :being_resolved, :resolved
    attr_reader :name, :action, :args, :coord, :state

    def initialize(name, action, args)
      @name = name
      @action = action
      @args = args
      if action == :at
        @coord = @args
        @state = :resolved
      else
        @coord = nil
        @state = :unresolved
      end
    end

    def resolved? = @state == :resolved
    def unresolved? = @state == :unresolved
    def start_resolution = @state = :being_resolved

    def set_coord(coord)
      @coord = coord
      @state = :resolved
    end

    def to_s
      "Instruction[#{name}, :#{action}, :#{state}, args=#{args.inspect}]"
    end

    def inspect
      to_s
    end
  end

  def do_part1(lines)
    instructions = parse(lines)
    x, y = resolve(instructions, 'SHOVEL')
    "#{x}#{@testing ? ';' : ','}#{y}"
  end

  def do_part2(lines)
    no_tests

    instructions = parse(lines)
    x, y = resolve(instructions, 'X')
    "#{x}#{@testing ? ';' : ','}#{y}"
  end

  def resolve(instructions, name)
    puts "resolving #{name}" if $DEBUG
    xs = instructions[name]
    return resolve_undefined(instructions, name) if xs.empty?

    # Have we already calculated it?
    resolved = xs.detect { |i| i.resolved? }
    return resolved.coord if resolved

    # Loop through xs, trying to resolve any unresolved ones
    xs.select(&:unresolved?).each do |instruction|
      instruction.start_resolution
      coord = case instruction.action
              when :at
                # Should already have been returned above because :at
                # instructions are :resolved
                instruction.args
              when :from
                other_loc = resolve(instructions, instruction.args.last)
                [other_loc[0] + instruction.args[0], other_loc[1] + instruction.args[1]] if other_loc
              when :between
                loc0 = resolve(instructions, instruction.args[0])
                loc1 = resolve(instructions, instruction.args[1])
                # do this??
                # loc0 = resolve(instructions, instruction.args[0]) if loc0.nil? && !loc1.nil? # give loc0 a second chance
                [loc0[0] + (loc1[0] - loc0[0]) / 2, loc0[1] + (loc1[1] - loc0[1]) / 2] if loc0 && loc1
              end
      next unless coord

      puts "  #{instruction} resolved to #{coord}" if $DEBUG
      instruction.set_coord(coord)
      return coord
    end

    nil
  end

  def resolve_undefined(instructions, name)
    puts "resolving undefined #{name}" if $DEBUG
    # There is no instruction for name, though name is referenced. Find the
    # reference and solve for the name of the instruction in which it is.
    #
    # For some weird reason if I also filter by :unresolved actual
    # unresolved instructions are missed. So filter them out in a separate step.

    # **************** FIXME ****************

    refs = instructions.values.flatten.select do |i|
      i.args.any? { |n| n == name }
    end
    puts refs.inspect if $DEBUG
    refs = refs.select { |i| i.unresolved? }
    if refs.length > 1
      puts refs.inspect if $DEBUG
      raise "resolve_undefined(#{name}): name referenced more than once"
    end
    if refs.empty?
      puts "resolve_undefined(#{name}): no unresolved references, returning nil" if $DEBUG
      return nil
    end

    ref = refs.first
    puts "  ref being resolved is #{ref.inspect}" if $DEBUG

    # Get the location of the node that refers to name.
    x, y = resolve(instructions, ref.name)

    # It can't be an :at (there'd be no name) or :from (because the name
    # would have to be defined), it must be a :between. And we know where it
    # is. So solve for it.
    middle = [x, y]
    not_x_end_name = ref.detect do |i|
      x.args.detect { |name| name != name }
    end
    one_end = resolve(instructions, not_x_end_name)

    # We now have the middle and one end. Name must be at the other end.
    x_diff = middle[0] - one_end[0]
    y_diff = middle[1] - one_end[1]
    x = middle[0] - x_diff
    y = middle[1] - y_diff

    # Create an instruction for name
    instructions[name] = Instruction.new(name, :at, [x, y]) # state will be :resolved
    [x, y]
  end

  def parse(lines)
    instructions = Hash.new { |h, k| h[k] = [] }
    lines.each do |line|
      words = line.split(' ')
      name = words[0]
      instructions[name] << if words[2] == 'at'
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
