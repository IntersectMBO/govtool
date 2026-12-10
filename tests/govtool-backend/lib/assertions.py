from typing import Union, _TypedDictMeta, get_args, get_origin


def assert_data_type(typed_dict: _TypedDictMeta, result_data):
    for key, val in typed_dict.__annotations__.items():
        expected = typed_dict.__annotations__[key]
        # Optional[T]: the backend answers null for a figure it does not have,
        # never 0 (D179), so null passes and anything else must be a T.
        if get_origin(expected) is Union and type(None) in get_args(expected):
            if result_data[key] is None:
                continue
            expected = next(t for t in get_args(expected) if t is not type(None))
            assert isinstance(
                result_data[key], expected
            ), f"{typed_dict.__name__}.{key} should be of type {expected} or None got {type(result_data[key])}"
            continue
        if typed_dict.__annotations__[key] == float:
            assert isinstance(result_data[key], float) or isinstance(
                result_data[key], int
            ), f"{dir(typed_dict.__name__)}.{key} should be of type {typed_dict.__annotations__[key]} got {type(result_data[key])}"

        else:
            assert isinstance(
                result_data[key], typed_dict.__annotations__[key]
            ), f"{dir(typed_dict.__name__)}.{key} should be of type {typed_dict.__annotations__[key]} got {type(result_data[key])}"
