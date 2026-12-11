# PFL TP1: Road Map Graphs in Haskell

A small Haskell library of graph functions on a road network. It finds every shortest path between two cities
with Dijkstra's algorithm and solves the Travelling Salesman Problem with dynamic programming.

<p align="center">
  <img src="docs/media/hero.png" width="800" alt="The gTest1 road map with the shortest path from city 0 to city 4 (0, 7, 6, 5, 4; distance 21) highlighted.">
</p>

## About

This was the first practical assignment for **Functional and Logic Programming (PFL)** in the
Informatics and Computing Engineering bachelor's (L.EIC) at **FEUP**, University of Porto. We did it in autumn 2024 (2024/25),
as a team of two. The course provided the types and the function signatures. Our job was to implement the functions.

A road map is a list of undirected, weighted roads: `type RoadMap = [(City, City, Distance)]`.

## Features

| Function | What it does |
|---|---|
| `cities :: RoadMap -> [City]` | All cities in the road map |
| `areAdjacent :: RoadMap -> City -> City -> Bool` | Whether two cities share a road |
| `distance :: RoadMap -> City -> City -> Maybe Distance` | Length of the direct road between two cities |
| `adjacent :: RoadMap -> City -> [(City, Distance)]` | Neighbours of a city and their distances |
| `pathDistance :: RoadMap -> Path -> Maybe Distance` | Total length of a path, or `Nothing` if a road is missing |
| `rome :: RoadMap -> [City]` | The cities with the most roads |
| `isStronglyConnected :: RoadMap -> Bool` | Whether every city can reach every other |
| `shortestPath :: RoadMap -> City -> City -> [Path]` | **All** shortest paths between two cities |
| `travelSales :: RoadMap -> Path` | An optimal TSP tour, or `[]` if none exists |

## Tech stack and technical highlights

- **Haskell** (GHC), using only `Data.List`, `Data.Array` and `Data.Bits`.
- **`shortestPath`: Dijkstra that keeps ties.** Each city stores a *list* of predecessors. A shorter distance
  replaces the list, and an equal distance adds to it. Backtracking from the destination then rebuilds every shortest path.
  The priority queue is a **min-heap we wrote ourselves** on an immutable `Data.Array` (insert, bubble-up, extract-min, bubble-down).
  It runs in O((V + E) log V).
- **`travelSales`: Held-Karp dynamic programming.** Subsets of cities are encoded as bitmasks. A
  `Data.Array` table indexed by `(city, subset)` holds the best distance and path for each entry. The recurrence is
  `f(i, S) = min over c in S of d(i, c) + f(c, S \ {c})`, and distances are read from an adjacency matrix in O(1).
  It runs in O(n² · 2ⁿ) time and O(n · 2ⁿ) space.

The [report](docs/report.pdf) explains both algorithms in detail.

## Project structure

```
├── TP1.hs          all functions, helpers and the test graphs gTest1–gTest3
└── docs/
    ├── report.pdf  report: algorithms, data structures, complexity, contributions
    ├── project.json
    └── media/      hero image, thumbnail, diagram source
```

## Build and run

You need GHC (we used 9.10.1). `TP1.hs` is a module with no `main`, so load it in GHCi:

```sh
ghci TP1.hs
```

```haskell
ghci> shortestPath gTest1 "0" "4"
[["0","7","6","5","4"]]
ghci> travelSales gTest2    -- a closed tour through all 4 cities of length 80
ghci> pathDistance gTest2 ["0","1","3","2","0"]
Just 80
ghci> isStronglyConnected gTest3
False
```

Limitations:

- `shortestPath` and `travelSales` use city names as array indices, so cities must be named `"0"`, `"1"`, … , `"n-1"`.
- The heap used by `shortestPath` holds at most 100 entries.

## Credits

Class 2, Group 3. The work was split 50/50:

- **Alexandre Costa** (me): `cities`, `areAdjacent`, `distance`, `adjacent`, `pathDistance` and `shortestPath`,
  including the Dijkstra variant and the min-heap.
- **Sofia Gonçalves**: `rome`, `isStronglyConnected` and `travelSales` (Held-Karp).

## Links

- Report: [docs/report.pdf](docs/report.pdf)
