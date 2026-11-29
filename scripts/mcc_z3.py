"""Run the optional Z3 proof worker. Use libz3 when the CLI is absent."""

import ctypes
import os
import shutil
import sys


def library_worker():
    for soname in ("libz3.so.4", "libz3.so"):
        try:
            z3 = ctypes.CDLL(soname)
            break
        except OSError:
            continue
    else:
        return 1

    def bind(name, result, *args):
        fn = getattr(z3, name)
        fn.restype, fn.argtypes = result, args
        return fn

    ptr = ctypes.c_void_p
    error_callback = ctypes.CFUNCTYPE(None, ptr, ctypes.c_uint)
    errors = []
    on_error = error_callback(lambda _, code: errors.append(code))
    config = bind("Z3_mk_config", ptr)()
    context = bind("Z3_mk_context", ptr, ptr)(config)
    bind("Z3_del_config", None, ptr)(config)
    try:
        bind("Z3_set_error_handler", None, ptr, error_callback)(context, on_error)
        evaluate = bind("Z3_eval_smtlib2_string", ctypes.c_char_p, ptr, ctypes.c_char_p)
        output = evaluate(context, sys.stdin.buffer.read())
        if errors or output is None:
            return 1
        sys.stdout.buffer.write(output)
        return 0
    finally:
        bind("Z3_del_context", None, ptr)(context)


if __name__ == "__main__":
    executable = os.environ.get("MCC_Z3") or shutil.which("z3")
    if executable:
        os.execvp(executable, [executable, "-smt2", "-in"])
    sys.exit(library_worker())
