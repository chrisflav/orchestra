#!/bin/sh
# Smoke test for docker/secretary.Dockerfile: does the image do the secretary's work, end to end?
#
# Run inside the image as the user a pod uses, with `$HOME` mounted over (CI does it in
# .github/workflows/docker-agent.yml):
#
#   docker run --rm --tmpfs /home/agent:mode=0777,exec \
#     -v "$PWD/docker/secretary-check.sh:/check.sh:ro" secretary sh /check.sh
#
# It writes a small .xlsx with openpyxl and a .docx with python-docx, converts both to PDF with
# LibreOffice, and reads the text back with pdftotext; then renders a page with pdftoppm, joins the
# PDFs with pdfunite, and typesets a KOMA-Script letter with LuaLaTeX. Each step fails the check
# when its output is missing, rather than when a tool merely is.
set -eu

fail() { echo "FAIL: $*" >&2; exit 1; }

for tool in soffice pdftoppm pdftotext pdfunite lualatex kpsewhich python3 jq node khal vdirsyncer claude; do
  command -v "$tool" >/dev/null || fail "missing: $tool"
done
[ "$(id -u)" -ne 0 ] || fail "runs as root; claude refuses that"

work="$(mktemp -d)"
cd "$work"

# Umlauts on purpose: the forms are German, and a font or encoding problem shows up there first.
python3 - <<'PY'
import openpyxl, docx

wb = openpyxl.Workbook()
ws = wb.active
ws.title = "Abrechnung"
ws["A1"] = "Auslagenerstattung"
ws["A2"] = "Fahrtkosten Müller"
# Wide enough for the text: Calc clips a cell's overflow into a filled neighbour, and so does its PDF.
ws.column_dimensions["A"].width = 30
ws["B2"] = 42.5
ws["B3"] = "=B2*2"
wb.save("reimbursement.xlsx")

d = docx.Document()
d.add_heading("Antragsformular", level=1)
d.add_paragraph("Größe des Vereins: zwölf Mitglieder")
d.save("form.docx")
PY

# LibreOffice keeps its profile under $HOME, the mounted emptyDir.
soffice --headless --convert-to pdf --outdir out reimbursement.xlsx form.docx >/dev/null
[ -s out/reimbursement.pdf ] || fail "xlsx was not converted to PDF"
[ -s out/form.pdf ] || fail "docx was not converted to PDF"

pdftotext out/reimbursement.pdf xlsx.txt
grep -q "Auslagenerstattung" xlsx.txt || fail "xlsx PDF lacks its heading: $(cat xlsx.txt)"
grep -q "Müller" xlsx.txt || fail "xlsx PDF lost the umlaut: $(cat xlsx.txt)"
# The formula was computed on conversion, not left as text: 2 × 42.5.
grep -q "85" xlsx.txt || fail "xlsx PDF lacks the computed amount: $(cat xlsx.txt)"

pdftotext out/form.pdf docx.txt
grep -q "Antragsformular" docx.txt || fail "docx PDF lacks its heading: $(cat docx.txt)"
grep -q "Größe" docx.txt || fail "docx PDF lost the umlaut: $(cat docx.txt)"

# An old binary .doc form, made here, turned into a .docx python-docx can fill.
soffice --headless --convert-to doc --outdir legacy form.docx >/dev/null
[ -s legacy/form.doc ] || fail "no .doc written"
soffice --headless --convert-to docx --outdir back legacy/form.doc >/dev/null
python3 -c 'import docx, sys; t = "\n".join(p.text for p in docx.Document(sys.argv[1]).paragraphs); assert "Antragsformular" in t, t' \
  back/form.docx || fail ".doc did not convert back to a readable .docx"
# And a spreadsheet the same way, .xlsx to .xls and back.
soffice --headless --convert-to xls --outdir legacy reimbursement.xlsx >/dev/null
soffice --headless --convert-to xlsx --outdir back legacy/reimbursement.xls >/dev/null
python3 -c 'import openpyxl, sys; assert openpyxl.load_workbook(sys.argv[1])["Abrechnung"]["A2"].value == "Fahrtkosten Müller"' \
  back/reimbursement.xlsx || fail ".xls did not convert back to a readable .xlsx"

pdftoppm -png -r 50 -f 1 -l 1 out/form.pdf page
ls page*.png >/dev/null 2>&1 || fail "pdftoppm rendered no page"

pdfunite out/reimbursement.pdf out/form.pdf joined.pdf
pdftotext joined.pdf joined.txt
grep -q "Auslagenerstattung" joined.txt && grep -q "Antragsformular" joined.txt \
  || fail "pdfunite lost a document"

# The fonts a German form expects, by the names it uses.
for font in "Liberation Sans" "Liberation Serif" "Carlito" "Caladea" "DejaVu Sans"; do
  fc-list | grep -q "$font" || fail "font missing: $font"
done

cat > letter.tex <<'TEX'
\documentclass[paper=a4]{scrlttr2}
\usepackage{fontspec}
\usepackage[ngerman]{babel}
\begin{document}
\begin{letter}{Verein e.V.}
\opening{Sehr geehrte Damen und Herren,}
anbei die Abrechnung für März.
\closing{Mit freundlichen Grüßen}
\end{letter}
\end{document}
TEX
lualatex -interaction=nonstopmode -halt-on-error letter.tex >/dev/null || fail "lualatex failed: $(tail -20 letter.log)"
pdftotext letter.pdf letter.txt
grep -q "Abrechnung" letter.txt || fail "the letter lacks its text: $(cat letter.txt)"

echo "secretary image OK"
