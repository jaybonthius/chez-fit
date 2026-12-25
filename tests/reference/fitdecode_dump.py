"""Writes, as Scheme data, what fitdecode decodes from each file named on the
command line."""

import math
import sys

import fitdecode


def string(s):
    return '"' + "".join(
        c if " " <= c <= "~" and c not in '"\\' else "\\x%x;" % ord(c) for c in s
    ) + '"'


def value(x):
    if x is None:
        return "#f"
    if isinstance(x, str):
        return string(x) if x else "#f"
    if isinstance(x, float):
        if math.isnan(x):
            return "+nan.0"
        if math.isinf(x):
            return "+inf.0" if x > 0 else "-inf.0"
        return repr(x)
    if isinstance(x, int):
        return str(int(x))
    if isinstance(x, bytes):
        return "#vu8(%s)" % " ".join(str(b) for b in x)
    if all(v is None for v in x):
        return "#f"
    return "#(%s)" % " ".join(value(v) for v in x)


def scaled(field):
    v = field.value
    if isinstance(v, (tuple, list)):
        if all(e is None or isinstance(e, (int, float)) for e in v):
            return value(v)
        return value(field.raw_value)
    if isinstance(v, (int, float)) and not isinstance(v, bool):
        return value(v)
    return value(field.raw_value)


def dump(frame):
    fields, developers = [], []
    for field in frame.fields:
        definition = field.field_def
        if definition is not None and definition.is_dev:
            developers.append(
                "#(%d %d %s)"
                % (definition.dev_data_index, definition.def_num, value(field.raw_value))
            )
            continue
        number = field.def_num
        # The timestamp of a compressed header has no definition.
        if number is None:
            number = 253
        name = field.name.replace("_", "-")
        identity = str(number) if field.name.startswith("unknown") else string(name)
        expanded = definition is None and number != 253
        fields.append(
            "#(%d %s %s %s %s)"
            % (number, identity, value(field.raw_value), scaled(field), "#t" if expanded else "#f")
        )
    print("(%d (%s) (%s))" % (frame.global_mesg_num, "".join(fields), "".join(developers)))


def main():
    for name in sys.argv[1:]:
        print("(file %s)" % string(name))
        try:
            with fitdecode.FitReader(name, check_crc=fitdecode.CrcCheck.RAISE) as reader:
                for frame in reader:
                    if frame.frame_type == fitdecode.FIT_FRAME_DATA:
                        dump(frame)
        except Exception as error:
            print("(failed %s)" % string(str(error)))
        sys.stdout.flush()


main()
