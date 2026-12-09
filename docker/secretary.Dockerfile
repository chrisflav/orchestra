# The image the secretary resident runs in: the agent image plus office tools.
#
# A resident has no repository to name an image for it, so it runs in `execution.options.image`
# unless its `resident` block names one (`execution_image`; docs/interactive.md). The secretary's
# work is paperwork — filling a club's .xlsx reimbursement template and handing it back as a PDF
# with every filled page, converting a .doc form, looking at what a PDF page actually shows — and
# none of that is something the generic agent image should carry: it stays free of task-specific
# tools, and this is built on top of it instead (docs/kubernetes.md, "the image a task's image is
# built from"). Everything the backend needs therefore comes from the base unchanged: the CLI, the
# non-root `agent` user, `$HOME` at /home/agent, jq, node, khal and vdirsyncer.
#
# What this adds, all from Debian:
#
#   LibreOffice   headless only (`-nogui`): `soffice --headless --convert-to pdf|xlsx|docx`, for
#                 Calc and Writer documents, including the old binary .xls and .doc
#   fonts         the metric-compatible ones, so a German form laid out in Arial, Times New Roman,
#                 Calibri or Cambria keeps its line breaks and page count when it is rendered here:
#                 Liberation (Arial/Times/Courier), Carlito (Calibri), Caladea (Cambria), DejaVu
#   poppler       `pdftoppm` to look at a page, `pdftotext` to read one, `pdfunite` to join them
#   openpyxl, python-docx
#                 to fill a template rather than retype it. Debian's packages, on the system
#                 Python: there is no pip in the sandbox, and a library installed at runtime under
#                 the masked `$HOME` is gone with the pod
#   TeX Live      what the secretary already writes letters with: LuaLaTeX, KOMA-Script, German
#                 hyphenation. Debian's split of TeX Live, about `scheme-medium` — not the full
#                 distribution, which is several gigabytes more
#
# Size is the thing to watch: `--no-install-recommends` throughout (LibreOffice's recommends alone
# pull in Java and a GUI toolkit), and the apt lists dropped in the same layer.

# The agent image this builds on. CI passes the one it has just built from the same commit, so the
# two always agree; the default is for a local `docker build`.
ARG AGENT_IMAGE=ghcr.io/chrisflav/orchestra-agent:latest
FROM ${AGENT_IMAGE}

# The base ends as `agent`; apt needs root, and the image goes back to `agent` below.
USER root

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      libreoffice-calc-nogui \
      libreoffice-writer-nogui \
      fontconfig \
      fonts-liberation2 \
      fonts-dejavu-core \
      fonts-crosextra-carlito \
      fonts-crosextra-caladea \
      poppler-utils \
      python3-openpyxl \
      python3-docx \
      `# TeX Live: LuaLaTeX and fontspec, KOMA-Script (in -latex-recommended), the usual packages` \
      `# a letter reaches for (-latex-extra), Latin Modern and the standard fonts, and German.` \
      texlive-luatex \
      texlive-latex-recommended \
      texlive-latex-extra \
      texlive-fonts-recommended \
      texlive-lang-german \
      lmodern \
 && rm -rf /var/lib/apt/lists/* \
 && fc-cache -f \
 && soffice --version \
 && pdftotext -v \
 && lualatex --version | head -1 \
 && python3 -c 'import openpyxl, docx'

# Back to the base image's user: Claude Code refuses to run as root (see agent.Dockerfile).
USER agent
