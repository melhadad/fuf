"""Checks the notebook kernel: values, errors, accents, sentences and interrupting."""
import sys
import time
from jupyter_client.manager import start_new_kernel

km, kc = start_new_kernel(kernel_name="surge")


def run(code):
    shown = []

    def hook(m):
        c = m["content"]
        shown.append(str(c.get("evalue") or c.get("data", {}).get("text/plain") or c.get("text") or ""))
    status = kc.execute_interactive(code, timeout=60, output_hook=hook)["content"]["status"]
    return status, "".join(shown)


def check(code, status, text):
    result = run(code)
    print("ok  " if result[0] == status and text in result[1] else "FAIL", code[:50], result[0], repr(result[1][-80:]))
    return result[0] == status and text in result[1]


good = [
    check("(defvar *x* 41)", "ok", "*X*"),
    check("(+ *x* 1)", "ok", "42"),
    check("(car 5)", "error", "LIST"),
    check('"é — ש"', "ok", "é — ש"),
    check("(uni-string (cons '(tense past) (get-test 't1)))", "ok", "This car was expensive."),
]
kc.execute("(loop)")
time.sleep(2)
km.interrupt_kernel()
time.sleep(4)
good.append(check("(+ 40 2)", "ok", "42"))
kc.stop_channels()
km.shutdown_kernel()
sys.exit(0 if all(good) else 1)
