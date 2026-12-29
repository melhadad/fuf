# FUF 5.4 and SURGE 2.4 in a Jupyter notebook
#   docker build -t fuf .
#   docker run --rm -p 127.0.0.1:8888:8888 fuf
FROM python:3.13-slim-trixie
LABEL description="FUF and SURGE text generation system with a Jupyter notebook"

RUN apt-get update && apt-get install -y --no-install-recommends sbcl && rm -rf /var/lib/apt/lists/*
RUN pip install --no-cache-dir "jupyterlab>=4,<5" "ipykernel>=6,<8"

COPY . /opt/fuf
RUN cd /tmp && sbcl --non-interactive --no-userinit --load /opt/fuf/tools/build.lisp > build.log 2>&1 \
      || { tail -50 build.log; exit 1; } ; \
    mv surge /usr/local/bin/surge && rm -rf build.log /root/.cache && \
    python /opt/fuf/notebook/start-notebook.py --install-kernel /usr/local/bin/surge

RUN useradd --create-home surge
USER surge
WORKDIR /home/surge
RUN cp /opt/fuf/notebook/SURGE-2.4.ipynb . && cp -r /opt/fuf/surge/inputs inputs && mkdir work

EXPOSE 8888
# No password: the documented "docker run" command only accepts connections from this computer
CMD ["jupyter", "lab", "--ip=0.0.0.0", "--port=8888", "--no-browser", "--IdentityProvider.token=", "SURGE-2.4.ipynb"]
