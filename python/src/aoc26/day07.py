from dataclasses import dataclass

import sympy


@dataclass(frozen=True)
class At:
    x: int
    y: int


@dataclass(frozen=True)
class Offset:
    dx: int
    dy: int
    origin: str


@dataclass(frozen=True)
class Between:
    first: str
    second: str


type Definition = At | Offset | Between


def part1(inputs: str) -> tuple[int, int]:
    instructions: dict[str, Definition] = {}

    for line in inputs.splitlines():
        match line.split():
            case [label, 'is', 'at', coords]:
                x, y = coords.split(',')
                instructions[label] = At(int(x), int(y))
            case [label, 'is', 'between', first, 'and', second]:
                instructions[label] = Between(first, second)
            case [label, 'is', offset, 'from', origin]:
                dx, dy = offset.split(',')
                instructions[label] = Offset(int(dx), int(dy), origin)
            case _:
                raise ValueError(f'cannot parse: {line}')

    def locate(label: str) -> tuple[int, int]:
        if label not in instructions:
            raise ValueError(f'no position defined for label {label}')

        match instructions[label]:
            case At(x, y):
                return (x, y)
            case Offset(dx, dy, origin):
                origin_x, origin_y = locate(origin)
                return (origin_x + dx, origin_y + dy)
            case Between(first, second):
                first_x, first_y = locate(first)
                second_x, second_y = locate(second)
                return ((first_x + second_x) // 2, (first_y + second_y) // 2)

    return locate('SHOVEL')


def part2(inputs: str) -> tuple[int, int]:
    labels = {}
    x_equations = []
    y_equations = []

    for line in inputs.splitlines():
        match line.split():
            case [label, 'is', 'at', coords]:
                x, y = coords.split(',')
                labels[label] = sympy.Symbol(label)
                x_equations.append(
                    sympy.Eq(labels[label], int(x), evaluate=False)
                )
                y_equations.append(
                    sympy.Eq(labels[label], int(y), evaluate=False)
                )
            case [label, 'is', 'between', first, 'and', second]:
                labels[label] = sympy.Symbol(label)
                labels[first] = sympy.Symbol(first)
                labels[second] = sympy.Symbol(second)
                x_equations.append(
                    sympy.Eq(
                        labels[label],
                        (labels[first] + labels[second]) / 2,
                        evaluate=False,
                    )
                )
                y_equations.append(
                    sympy.Eq(
                        labels[label],
                        (labels[first] + labels[second]) / 2,
                        evaluate=False,
                    )
                )
            case [label, 'is', offset, 'from', origin]:
                dx, dy = offset.split(',')
                labels[label] = sympy.Symbol(label)
                labels[origin] = sympy.Symbol(origin)
                x_equations.append(
                    sympy.Eq(
                        labels[label], labels[origin] + int(dx), evaluate=False
                    )
                )
                y_equations.append(
                    sympy.Eq(
                        labels[label], labels[origin] + int(dy), evaluate=False
                    )
                )
            case _:
                raise ValueError(f'cannot parse: {line}')

    symbols = list(labels.values())

    if 'X' not in labels:
        raise ValueError('no position defined for label X')

    (x_values,) = sympy.linsolve(x_equations, symbols)
    (y_values,) = sympy.linsolve(y_equations, symbols)

    index = symbols.index(labels['X'])

    return (int(x_values[index]), int(y_values[index]))  # pyright: ignore[reportIndexIssue]
