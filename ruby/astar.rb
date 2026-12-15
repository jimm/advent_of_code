require 'rb_heap' # https://github.com/florian/rb_heap
require_relative 'point'

ASTAR_NEIGHBOR_DELTAS = [Point.new(-1, 0), Point.new(1, 0), Point.new(0, -1), Point.new(0, 1)]

# `astar_path` implements an A* algorithm that works (by default) on a Map
# and returns a path of Point coordinates.
#
# Arguments:
#
# - `map`: only used by `clear_func`, presumed to be a Map by the default
#         `clear_func`.
#
# - `start`: a Point
#
# - `goal`: a Point
#
# Optional arguments:
#
# - `clear_cells`: an Array of values that can be travelled upon. By default
#                  '.' (the most common "empty" Map value) but you might
#                  want to also pass in characters representing other things
#                  like robots or goal location characters.
#
# - `heuristic_func`: a callable lambda/Proc that takes two path values and
#                     returns an integer.
#
# - `neighbor_func`: a callable lambda/Proc that takes a location and
#                    delta_point. Returns a neighboring location (by default
#                    a Point that is arg + delta). arg + delta.
#
# - `clear_func: a callable lambda/Proc predicate that must return true if
#                it's OK for the path to go to the given location. Given
#                `map` and a neighbor (by default a Point). By default,
#                returns true if the value at the neighbor is one of
#                `clear_cells`.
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
  came_from_keys = Set.new # optimization instead of came_from.keys.include?
  gscore = { start => 0 }
  fscore = { start => heuristic_func.call(start, goal) }
  oheap = Heap.new { |a, b| fscore[a] < fscore[b] }
  oheap << start
  items_in_heap = Set.new # optimization instead of oheap.to_a.include?
  items_in_heap.add(start)

  while oheap.size > 0
    current = oheap.pop
    items_in_heap.delete(current)
    if current == goal
      data = []
      while came_from_keys.include?(current)
        data << current
        current = came_from[current]
      end
      return data.reverse
    end

    close_set.add(current)
    ASTAR_NEIGHBOR_DELTAS.each do |delta|
      neighbor = neighbor_func.call(current, delta)
      next unless clear_func.call(map, neighbor)

      tentative_g_score = gscore[current] + heuristic_func.call(current, neighbor)
      gs = gscore.fetch(neighbor, 0)

      next if close_set.include?(neighbor) && tentative_g_score >= gs

      next unless tentative_g_score < gs || !items_in_heap.include?(neighbor)

      came_from[neighbor] = current
      came_from_keys.add(neighbor)
      gscore[neighbor] = tentative_g_score
      fscore[neighbor] = tentative_g_score + heuristic_func.call(neighbor, goal)
      oheap << neighbor
      items_in_heap.add(neighbor)
    end
  end
  puts 'astar_path: no path found' if $DEBUG
  []
end
