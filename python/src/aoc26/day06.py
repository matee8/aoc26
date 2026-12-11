import collections
import itertools
import math


def part1(inputs: str) -> int:
    instructions = read_instructions(inputs.split())

    grid = build_grid(instructions)

    middle = len(grid) // 2

    return int(grid[middle][middle])


def part2(inputs: str) -> tuple[int, int]:
    instructions = read_instructions(inputs.split())

    grid = build_grid(instructions)

    side = len(grid)

    grids = [
        grid,
        grid[::-1],
        [list(r) for r in zip(*grid)],
        [list(r) for r in zip(*grid)][::-1],
    ]
    grids.extend([[row[::-1] for row in g] for g in grids])

    for grid in grids:
        id_1_row, id_1_col = next(
            (row, col)
            for row, col in itertools.product(range(side), range(side))
            if grid[row][col] == '1'
        )
        id_2_row, id_2_col = next(
            (row, col)
            for row, col in itertools.product(range(side), range(side))
            if grid[row][col] == '2'
        )
        id_3_row, id_3_col = next(
            (row, col)
            for row, col in itertools.product(range(side), range(side))
            if grid[row][col] == '3'
        )

        if (id_2_row - id_1_row, id_2_col - id_1_col) == (
            29 - 47,
            59 - 30,
        ) and (
            id_3_row - id_1_row,
            id_3_col - id_1_col,
        ) == (56 - 47, 35 - 30):
            id_2026_row, id_2026_col = next(
                (row, col)
                for row, col in itertools.product(range(side), range(side))
                if grid[row][col] == '2026'
            )
            return (id_2026_row + 47 - id_1_row, id_2026_col + 30 - id_1_col)

    raise ValueError(
        'no rotation or reflection matches the anchors of IDs 1, 2 and 3'
    )


def read_instructions(inputs: list[str]) -> dict[str, set[str]]:
    instructions = collections.defaultdict(set)

    for instruction in inputs:
        cell, neighbors = instruction.split('-')
        neighbors = neighbors.split(',')

        for neighbor in neighbors:
            instructions[neighbor].add(cell)
            instructions[cell].add(neighbor)

    return instructions


def build_grid(instructions: dict[str, set[str]]) -> list[list[str]]:
    first_corner = next(
        cell for cell, neighbors in instructions.items() if len(neighbors) == 2
    )

    side = math.isqrt(len(instructions))

    grid: list[list[str]] = [[''] * side for _ in range(side)]
    grid[0][0] = first_corner
    right, down = instructions[first_corner]
    grid[0][1] = right
    grid[1][0] = down

    placed_ids = {first_corner, right, down}

    for col in range(1, side - 1):
        candidates = {
            n for n in instructions[grid[0][col]] if n not in placed_ids
        }
        (chosen_candidate,) = {
            n for n in candidates if len(instructions[n]) != 4
        }
        grid[0][col + 1] = chosen_candidate
        placed_ids.add(chosen_candidate)

    for row in range(1, side - 1):
        candidates = {
            n for n in instructions[grid[row][0]] if n not in placed_ids
        }
        (chosen_candidate,) = {
            n for n in candidates if len(instructions[n]) != 4
        }
        grid[row + 1][0] = chosen_candidate
        placed_ids.add(chosen_candidate)

    for row, col in itertools.product(range(1, side), range(1, side)):
        candidates_1 = {
            n for n in instructions[grid[row - 1][col]] if n not in placed_ids
        }
        candidates_2 = {
            n for n in instructions[grid[row][col - 1]] if n not in placed_ids
        }

        (chosen_candidate,) = candidates_1 & candidates_2
        grid[row][col] = chosen_candidate
        placed_ids.add(chosen_candidate)

    return grid
