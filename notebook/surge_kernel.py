"""Jupyter kernel for FUF and SURGE. It runs the surge program and sends it each cell.

Copyright (c) 1987-2027 Michael Elhadad. Released under the MIT License.
"""
import codecs
import os
import queue
import signal
import subprocess
import threading

from ipykernel.kernelapp import IPKernelApp
from ipykernel.kernelbase import Kernel

WINDOWS = os.name == "nt"


class SurgeKernel(Kernel):
    implementation = "surge"
    implementation_version = "1.0"
    language = "common-lisp"
    language_version = "FUF 5.4, SURGE 2.4"
    language_info = {
        "name": "common-lisp",
        "mimetype": "text/x-common-lisp",
        "codemirror_mode": "commonlisp",
        "pygments_lexer": "common-lisp",
        "file_extension": ".lisp",
    }
    banner = "FUF 5.4 and SURGE 2.4, copyright 1987-2027 Michael Elhadad"
    lisp = None

    def start_lisp(self):
        options = {} if WINDOWS else {"start_new_session": True}
        self.lisp = subprocess.Popen(
            [os.environ["SURGE_PROGRAM"], "--noinform", "--disable-debugger",
             "--no-sysinit", "--no-userinit", "--eval", "(fug5::notebook-server)"],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            bufsize=0, **options)
        self.output = queue.Queue()
        threading.Thread(target=self.read_output, args=(self.lisp, self.output),
                         daemon=True).start()

    @staticmethod
    def read_output(lisp, output):
        decoder = codecs.getincrementaldecoder("utf-8")("replace")
        while data := os.read(lisp.stdout.fileno(), 65536):
            output.put(decoder.decode(data))
        output.put(None)

    def stop_lisp(self):
        if self.lisp and self.lisp.poll() is None:
            self.lisp.kill()
            self.lisp.wait()
        self.lisp = None

    def show(self, text):
        if text and not self.silent:
            self.send_response(self.iopub_socket, "stream",
                               {"name": "stdout", "text": text.replace("\r\n", "\n")})

    def next_output(self):
        while True:
            try:
                return self.output.get(timeout=0.2)
            except queue.Empty:
                pass

    def do_execute(self, code, silent, store_history=True, user_expressions=None,
                   allow_stdin=False, **kwargs):
        self.silent = silent
        if self.lisp is None or self.lisp.poll() is not None:
            self.start_lisp()
        text = '"' + code.replace("\\", "\\\\").replace('"', '\\"') + '"\n'
        self.lisp.stdin.write(text.encode("utf-8"))
        reply = None                  # text after the output, once it starts
        while reply is None or "\x04" not in reply:
            try:
                chunk = self.next_output()
            except KeyboardInterrupt:
                if WINDOWS:           # cannot interrupt Lisp there: restart it
                    self.stop_lisp()
                    return self.error("Interrupted. SURGE was restarted, so run "
                                      "your definitions again.")
                self.lisp.send_signal(signal.SIGINT)
                continue
            if chunk is None:
                self.stop_lisp()
                return self.error("SURGE stopped. It will restart with the next cell.")
            if reply is None:
                shown, mark, rest = chunk.partition("\x1e")
                self.show(shown)
                if mark:
                    reply = rest
            else:
                reply += chunk
        status, _, result = reply.partition("\x04")[0].partition("\x1f")
        if status == "error":
            return self.error(result)
        if result and not silent:
            self.send_response(self.iopub_socket, "execute_result", {
                "execution_count": self.execution_count,
                "data": {"text/plain": result}, "metadata": {}})
        return {"status": "ok", "execution_count": self.execution_count,
                "payload": [], "user_expressions": {}}

    def error(self, message):
        content = {"ename": "Error", "evalue": message, "traceback": [message]}
        if not self.silent:
            self.send_response(self.iopub_socket, "error", content)
        return {"status": "error", "execution_count": self.execution_count, **content}

    def do_shutdown(self, restart):
        self.stop_lisp()
        return {"status": "ok", "restart": restart}


if __name__ == "__main__":
    IPKernelApp.launch_instance(kernel_class=SurgeKernel)
