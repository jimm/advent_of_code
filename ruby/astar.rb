# Requires the `rb_heap` gem: https://github.com/florian/rb_heap

require 'rb_heap'
require_relative 'point'

ASTAR_NEIGHBOR_DELTAS = [Point.new(-1, 0), Point.new(1, 0), Point.new(0, -1), Point.new(0, 1)]

# An A* algorithm that works on a Map and returns a path of coordinates.
# `map` is a Map, `start` and `goal` are Points. This code assumes that the
# Map contains walls '#' and clear cells '.' and nothing else.
#
# By overriding `clear_func` you can use something other than a Map or make
# the check more sophisticated.
def astar_path(
  map,                          # Map
  start,                        # Point(row, col)
  goal,                         # Point(row, col)
  clear_cells: ['.'],
  heuristic_func: ->(a, b) { a.manhattan_distance(b) },
  neighbor_func: ->(a, delta_point) { a + delta_point },
  clear_func: ->(m, p) { clear_cells.include?(m.at(p.row, p.col)) }
)
  close_set = Set.new
  came_from = {}
  gscore = { start => 0 }
  fscore = { start => heuristic_func.call(start, goal) }
  oheap = Heap.new { |a, b| fscore[a] < fscore[b] }
  oheap << start

  while oheap.size > 0
    current = oheap.pop
    if current == goal
      data = []
      while came_from.keys.include?(current)
        data << current
        current = came_from[current]
      end
      return data
    end

    close_set.add(current)
    ASTAR_NEIGHBOR_DELTAS.each do |delta|
      neighbor = neighbor_func.call(current, delta)
      next unless clear_func.call(map, neighbor)

      tentative_g_score = gscore[current] + heuristic_func.call(current, neighbor)
      gs = gscore.fetch(neighbor, 0)

      next if close_set.include?(neighbor) && tentative_g_score >= gs

      next unless tentative_g_score < gs || !oheap.to_a.include?(neighbor)

      came_from[neighbor] = current
      gscore[neighbor] = tentative_g_score
      fscore[neighbor] = tentative_g_score + heuristic_func.call(neighbor, goal)
      oheap << neighbor
    end
  end
  puts 'astar_path: no path found' if $DEBUG
  []
end
