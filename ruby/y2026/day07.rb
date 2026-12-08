#!/usr/bin/env ruby
#
# Lava Flows

# FIXME: a name can have more than one instruction!

require 'z3'
require_relative '../day'

class Day07 < Day
  class Instruction
    # state = :unresolved, :being_resolved, :resolved
    attr_reader :name, :action, :args, :coord

    def initialize(name, action, args)
      @name = name
      @action = action
      @args = args
      @coord = action == :at ? @args : nil
    end
  end

  def do_part1(lines)
    solve_for(lines, 'SHOVEL')
  end

  def do_part2(lines)
    no_tests
    solve_for(lines, 'X')
  end

  def solve_for(lines, goal)
    instructions = parse(lines)
    variables = {}
    solver = Z3::Solver.new
    instructions.values.flatten.each do |i|
      xvar, yvar = ensure_vars(variables, i.name)
      case i.action
      when :at
        solver.assert(xvar == i.coord[0])
        solver.assert(yvar == i.coord[1])
      when :from
        from_xvar, from_yvar = ensure_vars(variables, i.args[2])
        solver.assert(xvar == i.args[0] + from_xvar)
        solver.assert(yvar == i.args[1] + from_yvar)
      when :between
        v0_xvar, v0_yvar = ensure_vars(variables, i.args[0])
        v1_xvar, v1_yvar = ensure_vars(variables, i.args[1])
        solver.assert(xvar == v0_xvar + (v1_xvar - v0_xvar) / 2.0)
        solver.assert(yvar == v0_yvar + (v1_yvar - v0_yvar) / 2.0)
      end
    end
    raise 'error: not satisfiable' unless solver.satisfiable?

    model = solver.model
    # convert model to hash
    hash = model.to_h do |zvar, zvalue|
      [zvar.to_s, zvalue]
    end
    x = hash["#{goal}.x"]
    y = hash["#{goal}.y"]
    "#{x}#{@testing ? ';' : ','}#{y}"
  end

  def ensure_vars(variables, name)
    xname = "#{name}.x"
    yname = "#{name}.y"
    xvar = variables[xname] ||= Z3.Real(xname)
    yvar = variables[yname] ||= Z3.Real(yname)
    [xvar, yvar]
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
