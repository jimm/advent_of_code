class Trace
  attr_reader :name, :print_time

  def initialize(name, print_time, goes: [], allows: :goes, blocks: [])
    @name = name
    @print_time = print_time
    @goes = goes || []
    @allows = allows == :goes ? @goes : (allows || [])
    @blocks = blocks || []
  end

  # An odd definition of equals that lets us compare traces to both other
  # traces and names.
  def ==(other)
    case other
    when String
      other == @name
    when Trace
      other.name == @name
    else
      raise "Trace.== error unexpected `other` type #{other.class.name}"
    end
  end

  def blocks?(dir) = @blocks.include?(dir)
  def goes?(dir) = @goes.include?(dir)
  def allows?(dir) = @allows.include?(dir)
  def vertical?(_) = @name == '|'
  def horizontal?(_) = @name == '-'

  def to_s = "T(#{name})"

  @TRACES = {
    'F' => Trace.new('F', 5, goes: %i[down right], blocks: %i[left up]),
    '7' => Trace.new('7', 7, goes: %i[down left], blocks: %i[right up]),
    'L' => Trace.new('L', 11, goes: %i[up right], blocks: %i[left down]),
    'J' => Trace.new('J', 13, goes: %i[up left], blocks: %i[right down]),
    '-' => Trace.new('-', 3, goes: %i[left right], blocks: %i[up down]),
    '|' => Trace.new('|', 2, goes: %i[down up], blocks: %i[left right]),
    '#' => Trace.new('#', 0, blocks: %i[up down left right]),
    '.' => Trace.new('.', 0, allows: %i[up down left right])
  }

  def self.named(name) = @TRACES[name]
end
