#!/usr/bin/env python3
# https://adventofcode.com/2026
import dataclasses

@dataclasses.dataclass(frozen=True)
class D9Tile:
    char: str
    rendered: str
    print_time: int
    # ordered according to D9_SIDES
    # 0 => unknown, -1 => unlinked, +1 => linked
    links: tuple[int, ...]

#                  top   bottom     left    right
D9_SIDES    = [(-1, 0), (+1, 0), (0, -1), (0, +1)]
D9_OPPOSITE = [      1,       0,       3,       2]
D9_TILES = [
    D9Tile("#", " ",  0, (-1, -1, -1, -1)),
    D9Tile(".", "▒",  0,  (0,  0,  0,  0)),
    D9Tile("|", "│",  2, (+1, +1, -1, -1)),
    D9Tile("-", "─",  3, (-1, -1, +1, +1)),
    D9Tile("F", "┌",  5, (-1, +1, -1, +1)),
    D9Tile("7", "┐",  7, (-1, +1, +1, -1)),
    D9Tile("L", "└", 11, (+1, -1, -1, +1)),
    D9Tile("J", "┘", 13, (+1, -1, +1, -1)),
]
D9_POSSIBLE_TILES = D9_TILES[2:]
D9_TILE_BY_CHAR  = {tile.char:  tile for tile in D9_TILES}
D9_TILE_BY_LINKS = {tile.links: tile for tile in D9_TILES}

@dataclasses.dataclass(frozen=True)
class D9GridSpec:
    ni: int
    nj: int

    def __iter__(self):
        return ((i, j) for i in range(self.ni) for j in range(self.nj))

    def at(self, i: int, j: int) -> int:
        assert 0 <= i < self.ni and 0 <= j < self.nj, (self, (i, j))
        return i * self.nj + j

    def lookup(self, grid, i: int, j: int) -> str:
        if 0 <= i < self.ni and 0 <= j < self.nj:
            return grid[self.at(i, j)]
        else:
            return "#"

    def render(self, grid) -> str:
        return "".join(
            "".join(
                D9_TILE_BY_CHAR[grid[self.at(i, j)]].rendered
                for j in range(self.nj)
            ) + "\n"
            for i in range(self.ni)
        )

    def calc_print_time(self, grid) -> int:
        return sum(
            (1 + i + 1000 * j)
            * D9_TILE_BY_CHAR[grid[self.at(i, j)]].print_time
            for i in range(self.ni)
            for j in range(self.nj)
        )

    def iter_unknowns(self, grid):
        return (
            (i, j)
            for i, j in self
            if grid[self.at(i, j)] == "."
        )

    def neighbor_constraints(self, grid, i: int, j: int):
        return (
            D9_TILE_BY_CHAR[self.lookup(grid, i + di, j + dj)]
            .links[D9_OPPOSITE[side]]
            for side, (di, dj) in enumerate(D9_SIDES)
        )

    def local_deduce(self, grid):
        """Uses neighborhood information to deduce tiles."""
        grid = list(grid)
        pending = list(self.iter_unknowns(grid))
        while pending:
            i, j = pending.pop()
            if D9_TILE_BY_CHAR[self.lookup(grid, i, j)].char != ".":
                continue
            links = list(self.neighbor_constraints(grid, i, j))
            counts = {0: 0, -1: 0, +1: 0}
            for link in links:
                counts[link] += 1
            # every tile has 2 linked and 2 unlinked, so unknown can be
            # deduced if and only if 2 linked or 2 unlinked sides are known
            remaining = +1 if counts[-1] == 2 else -1 if counts[+1] == 2 else 0
            if counts[-1] > 2 or counts[+1] > 2:
                return None
            if remaining == 0:
                continue
            for side, link in enumerate(links):
                if link == 0:
                    links[side] = remaining
            grid[self.at(i, j)] = D9_TILE_BY_LINKS[tuple(links)].char
            for di, dj in D9_SIDES:
                other_tile = D9_TILE_BY_CHAR[self.lookup(grid, i + di, j + dj)]
                if other_tile.char == ".":
                    pending.append((i + di, j + dj))
        return grid

    def check_feasible(self, grid) -> bool | None:
        """Checks if the grid can still meet the single-loop constraint.

        None means feasible, False means infeasible, and True means solved."""
        visited = set()
        for i, j in self:
            tile = D9_TILE_BY_CHAR[grid[self.at(i, j)]]
            if tile.char in ("#", "."):
                continue
            pending = [(i, j)]
            partial = False
            loop_size = 0
            while pending:
                i, j = pending.pop()
                if (i, j) in visited:
                    continue
                visited.add((i, j))
                loop_size += 1
                tile = D9_TILE_BY_CHAR[grid[self.at(i, j)]]
                for (di, dj), link in zip(D9_SIDES, tile.links):
                    if link <= 0:
                        continue
                    neighbor = i + di, j + dj
                    if grid[self.at(*neighbor)] == ".":
                        partial = True
                    elif neighbor not in visited:
                        pending.append(neighbor)
            if loop_size and not partial:
                return loop_size == sum(1 for char in grid if char != "#")
        return None

    def global_deduce(self, grid):
        """Uses local_deduce & global single-loop constraint to deduce tiles.

        The implementation is quite inefficient since it re-scans the whole
        grid repeatedly and re-computes feasibility from scratch. (Takes ~2min
        for provided 140x140 input.) A faster approach would have been to
        track only the unknowns since the rest of the grid is static once
        known."""
        grid = self.local_deduce(grid)
        while True:
            for i, j in self.iter_unknowns(grid):
                constraints = list(self.neighbor_constraints(grid, i, j))
                possible_grids = []
                for possible in D9_POSSIBLE_TILES:
                    if not all(
                            c == 0 or c == p
                            for c, p in zip(constraints, possible.links)
                    ):
                        continue
                    possible_grid = list(grid)
                    possible_grid[self.at(i, j)] = possible.char
                    possible_grid = self.local_deduce(possible_grid)
                    if possible_grid is None:
                        continue
                    feasible = self.check_feasible(possible_grid)
                    if feasible is True:
                        return possible_grid
                    if feasible is None:
                        possible_grids.append(possible_grid)
                if len(possible_grids) == 1:
                    [grid] = possible_grids
                    break
            else:
                raise ValueError("puzzle requires higher lookahead than 1")

def d9_parse_grid(text):
    lines = [line.strip() for line in text.splitlines()]
    grid = [char for line in lines for char in line]
    return D9GridSpec(len(lines), len(lines[0])), grid

def day9a(text):
    gs, grid = d9_parse_grid(text)
    return gs.calc_print_time(gs.local_deduce(grid))

def day9b(text):
    gs, grid = d9_parse_grid(text)
    return gs.calc_print_time(gs.global_deduce(grid))

D9_INPUT1 = """
...#..
......
F...F.
L..7..
......
...#..
"""[1:]
D9_INPUT2 = """
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
"""[1:]

assert day9a(D9_INPUT1) == 290521
assert day9a(D9_INPUT2) == 1853455
assert day9b(D9_INPUT1) == 662985
assert day9b(D9_INPUT2) == 2663193

print('inp')
import pathlib
inp = pathlib.Path('/home/fyl/windows/Downloads/input.txt').read_text()
assert day9b(inp) == 8713616219
