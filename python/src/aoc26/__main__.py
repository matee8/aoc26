import sys
import time
from collections.abc import Callable

from aoc26 import day06, day07

type Solver = Callable[[str], object]

SOLVERS: dict[tuple[str, str], Solver] = {
    ('6', '1'): day06.part1,
    ('6', '2'): day06.part2,
    ('7', '1'): day07.part1,
    ('7', '2'): day07.part2,
}


def main() -> None:
    match sys.argv[1:]:
        case [day, '--benchmark'] if (day, '1') in SOLVERS:
            benchmark(SOLVERS[day, '1'], SOLVERS[day, '2'])
        case [day, part] if (day, part) in SOLVERS:
            run(f'Day {day} Part {part}', SOLVERS[day, part])
        case _:
            sys.exit('Usage: aoc26 <day> <part> | aoc26 <day> --benchmark')


def run(label: str, solver: Solver) -> None:
    inputs = sys.stdin.read()

    try:
        answer = solver(inputs)
    except ValueError as error:
        sys.exit(f'Invalid input: {error}')

    print(f'{label} output: {answer}')


def benchmark(part1: Solver, part2: Solver) -> None:
    inputs = sys.stdin.read()

    try:
        start = time.perf_counter_ns()
        text1 = str(part1(inputs))
        middle = time.perf_counter_ns()
        text2 = str(part2(inputs))
        end = time.perf_counter_ns()
    except ValueError as error:
        sys.exit(f'Invalid input: {error}')

    print(f'p1: {text1}')
    print(f'p2: {text2}')
    print(f'p1_ns: {middle - start}')
    print(f'p2_ns: {end - middle}')
    print(f'solve_ns: {end - start}')


if __name__ == '__main__':
    main()
