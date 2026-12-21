import math
import re
import sys
from pathlib import Path

NUMBER = re.compile(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[EeDd][+-]?\d+)?")
REL_TOLERANCE = 1e-3
ABS_TOLERANCE = 5e-4


def compare(actual_path, expected_path):
    actual_lines = Path(actual_path).read_text().splitlines()
    expected_lines = Path(expected_path).read_text().splitlines()

    if len(actual_lines) != len(expected_lines):
        print(
            f"Line count differs: {actual_path} ({len(actual_lines)}) vs "
            f"{expected_path} ({len(expected_lines)})"
        )
        return False

    for line_number, (actual, expected) in enumerate(
        zip(actual_lines, expected_lines), start=1
    ):
        actual_tokens = actual.split()
        expected_tokens = expected.split()

        if len(actual_tokens) != len(expected_tokens):
            print(f"Token count differs on line {line_number}")
            return False

        for actual_token, expected_token in zip(actual_tokens, expected_tokens):
            actual_is_number = NUMBER.fullmatch(actual_token) is not None
            expected_is_number = NUMBER.fullmatch(expected_token) is not None

            if actual_is_number and expected_is_number:
                actual_value = float(actual_token.replace("D", "E").replace("d", "e"))
                expected_value = float(
                    expected_token.replace("D", "E").replace("d", "e")
                )
                if not math.isclose(
                    actual_value,
                    expected_value,
                    rel_tol=REL_TOLERANCE,
                    abs_tol=ABS_TOLERANCE,
                ):
                    print(
                        f"Numeric values differ beyond tolerance on line {line_number}: "
                        f"{actual_token} vs {expected_token}"
                    )
                    return False
            elif actual_token != expected_token:
                print(
                    f"Text differs on line {line_number}: "
                    f"{actual_token!r} vs {expected_token!r}"
                )
                return False

    return True


if __name__ == "__main__":
    if not compare(sys.argv[1], sys.argv[2]):
        sys.exit(1)
