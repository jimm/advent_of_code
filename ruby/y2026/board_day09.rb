require_relative '../map'
require_relative 'trace_day09'

class Board < Map
  # Lists of predicate funcs; lists' results are OR'd together and if any
  # set matches then it's that trace.
  DETERMINING_RULES = {
    'F' => [%i[up_blocks_down? down_allows_up? left_blocks_right? right_allows_left?],
            %i[down_goes_up? right_goes_left?]],
    '7' => [%i[up_blocks_down? down_allows_up? left_allows_right? right_blocks_left?],
            %i[down_goes_up? left_goes_right?]],
    'L' => [%i[up_allows_down? down_blocks_up? left_blocks_right? right_allows_left?],
            %i[up_goes_down? right_goes_left?]],
    'J' => [%i[up_allows_down? down_blocks_up? left_allows_right? right_blocks_left?],
            %i[up_goes_down? left_goes_right?]],
    '-' => [%i[left_goes_right? right_goes_left?],
            %i[up_blocks_down? down_blocks_up?]],
    # %i[up_blocks_down? down_blocks_up? left_goes_right? right_allows_left?],
    # %i[up_blocks_down? down_blocks_up? left_allows_right? right_goes_left?],
    # %i[up_horizontal__? down_horizontal__?]],
    '|' => [%i[up_goes_down? down_goes_up?],
            %i[left_blocks_right? right_blocks_left?]]
    # %i[up_goes_down? down_allows_up? left_blocks_right? right_blocks_left?],
    # %i[up_allows_down? down_goes_up? left_blocks_right? right_blocks_left?],
    # %i[left_vertical__? right_vertical__?]]
  }

  # List of rules to determine if current loc can be a char. Keys are "can
  # it be this?" Trace names and values are dicts. Each dict contains
  # relative locs => a dict of rules that must all / must not apply. All of
  # the rule sets (:all and :none) must apply.
  POSSIBLE_RULES = {
    'F' => {
      [0, 0] => {
        all: %i[right_allows_left? down_allows_up?],
        none: %i[left_goes_right? up_goes_down?]
      }
    },
    '7' => {
      [0, 0] => {
        all: %i[left_allows_right? down_allows_up?],
        none: %i[right_goes_left? up_goes_down?]
      }
    },
    'L' => {
      [0, 0] => {
        all: %i[up_allows_down? right_allows_left?],
        none: %i[left_goes_right? down_goes_up?]
      }
    },
    'J' => {
      [0, 0] => {
        all: %i[up_allows_down? left_allows_right?],
        none: %i[right_goes_left? down_goes_up?]
      }
    },
    '-' => {
      [0, 0] => {
        all: %i[left_allows_right? right_allows_left?],
        none: %i[up_goes_down? down_goes_up?]
      },
      [-1, 0] => { none: %i[right_goes_down? left_goes_down?] },
      [1, 0] => { none: %i[right_goes_up? left_goes_up?] }
    },
    '|' => {
      [0, 0] => {
        all: %i[up_allows_down? down_allows_up?],
        none: %i[left_goes_right? right_goes_left?]
      },
      [0, -1] => { none: %i[up_goes_right? down_goes_right?] },
      [0,  1] => { none: %i[up_goes_left? down_goes_left?] }
    }
  }

  def initialize(lines, wrap_type = nil)
    super(lines, wrap_type)
    each do |ir, ic, val|
      set(ir, ic, Trace.named(val))
    end
  end

  def repair!
    num_deduced = 99
    num_deduced = deduce_missing_traces while num_deduced > 0
  end

  def fill_in!
    missing_coords = Set.new(find_all(Trace.named('.')))
    do_fill_in(missing_coords)
  end

  # Turns a symbol like :up_blocks_down?(r, c) into a call on another trace like
  # relative(:up, r, c).blocks?(:down). `args` should be row, col.
  def method_missing(sym, *args)
    parts = sym.to_s.split('_')
    other_trace_dir = parts[0].to_sym
    trace_method_sym = "#{parts[1]}?".to_sym
    dir = parts[2][..-2].to_sym # strip off the '?'

    other_trace = rel(other_trace_dir, *args)
    other_trace.send(trace_method_sym, dir)
  end

  def to_s
    @rows.map do |row|
      row.map(&:name).join
    end.join("\n")
  end

  def print_time
    sum = 0
    each do |r, c, trace|
      base_time = trace.print_time
      sum += base_time * (1 + r + c * 1000)
    end
    sum
  end

  # Deduces missing traces, fills them in, and returns the number of
  # traces deduced.
  def deduce_missing_traces
    # We can't modify the board as we go because that changes the
    # deductions incorrectly. Save deduced char and locs so we can set
    # them after deducing whatever we can.
    deduced = []
    each do |r, c, trace|
      next unless trace == '.'

      found = DETERMINING_RULES.detect do |trace_name, rule_sets|
        rule_sets.any? do |rule_set|
          rule_set.all? do |rule|
            send(rule, r, c)
          end
        end
      end
      deduced << [r, c, Trace.named(found[0])] if found # [name, rule_sets]
    end
    deduced.each { set(*it) }
    deduced.length
  end

  def do_fill_in(missing_coords)
    until missing_coords.empty?
      found = nil
      missing_coords.detect do |coord|
        traces = possible_traces_at(coord)
        if traces.length == 1
          found = [coord[0], coord[1], traces[0]]
          true
        else
          false
        end
      end

      raise "can't find anywhere that can only be one trace" if found.nil?

      set(*found)
      missing_coords.delete([found[0], found[1]])

    end
  end

  # Returns a list of legal traces for `coord`.
  def possible_traces_at(coord)
    POSSIBLE_RULES
      .map do |trace_name, coord_rule_sets|
        matches_rule_sets?(coord, coord_rule_sets) ? Trace.named(trace_name) : nil
    end
      .compact
  end

  def matches_rule_sets?(coord, coord_rule_sets)
    coord_rule_sets.keys.all? do |relative_coord|
      r = coord[0] + relative_coord[0]
      c = coord[1] + relative_coord[1]
      rule_sets = coord_rule_sets[relative_coord]
      return false if rule_sets.include?(:all) && !rule_sets[:all].all? { |rule| send(rule, r, c) }
      return false if rule_sets.include?(:none) && !rule_sets[:none].none? { |rule| send(rule, r, c) }

      true
    end
  end

  def find_missing_around(r, c)
    [[-1, 0], [1, 0], [0, -1], [0, 1]]
      .select { |dr, dc| at(r + dr, c + dc) == '.' }
      .map { |dr, dc| [r + dr, c + dc] }
  end

  # Returns trace in direction `dir` from [`r`, `c`]. If out of bounds
  # (nil), returns a wall '#'.
  def rel(dir, r, c)
    case dir
    when :up then at(r - 1, c)
    when :down then at(r + 1, c)
    when :left then at(r, c - 1)
    when :right then at(r, c + 1)
    when :nw then at(r - 1, c - 1)
    when :ne then at(r - 1, c + 1)
    when :sw then at(r + 1, c - 1)
    when :se then at(r + 1, c + 1)
    end || Trace.named('#')
  end

  def find_all(ch)
    coords = []
    each { |ir, ic, val| coords << [ir, ic] if val == ch }
    coords
  end
end

if __FILE__ == $PROGRAM_NAME
  require_relative '../aoc'

  aoc(__FILE__)
end
