"""Build a Quarto reference document from a PHUSE Word file.

Usage:
    python dev/make_adrg_reference_docx.py <source .docx> <output .docx>

    # ADRG template
    python dev/make_adrg_reference_docx.py <ADRG template .docx> inst/templates/adrg-v2/reference.docx
    # Completion guideline
    python dev/make_adrg_reference_docx.py <guideline .docx> inst/templates/adrg-v2/reference-guideline.docx

Requires pandoc on the PATH (the copy bundled with Quarto works).

Pandoc copies the styles, header and footer of the Word file into an empty
document. The result is then adjusted so that Quarto output matches the source:

* Heading 1 loses its automatic numbering, because Quarto numbers the sections.
* The title is taken out of the table of contents.
* A "Table" style with grid borders is added; pandoc applies it to every table.
* Fields in the page header are replaced by their displayed text. In the ADRG
  template this gives the literal text "Study <Protocol Number>", where the Word
  file looked up the title line.
"""

import re
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

BORDER = '<w:{side} w:val="single" w:sz="4" w:space="0" w:color="auto"/>'
TABLE_STYLE = (
    '<w:style w:type="table" w:customStyle="1" w:styleId="Table">'
    '<w:name w:val="Table"/><w:basedOn w:val="TableNormal"/><w:qFormat/>'
    '<w:pPr><w:spacing w:before="40" w:after="40" w:line="240" w:lineRule="auto"/></w:pPr>'
    "<w:tblPr><w:tblBorders>"
    + "".join(BORDER.format(side=s) for s in ("top", "left", "bottom", "right", "insideH", "insideV"))
    + "</w:tblBorders>"
    '<w:tblCellMar><w:left w:w="100" w:type="dxa"/><w:right w:w="100" w:type="dxa"/></w:tblCellMar>'
    "</w:tblPr></w:style>"
)


def edit_style(styles, style_id, func):
    pattern = r'<w:style [^>]*w:styleId="%s"[^>]*>.*?</w:style>' % style_id
    return re.sub(pattern, lambda m: func(m.group(0)), styles, flags=re.S)


def fix_styles(styles):
    styles = edit_style(styles, "Heading1", lambda s: re.sub(r"<w:numPr>.*?</w:numPr>", "", s, flags=re.S))
    styles = edit_style(styles, "Title", lambda s: re.sub(r"<w:outlineLvl [^>]*/>", "", s))
    styles = re.sub(r'<w:style [^>]*w:styleId="Table"[^>]*>.*?</w:style>', "", styles, flags=re.S)
    return styles.replace("</w:styles>", TABLE_STYLE + "</w:styles>")


def fix_header(header):
    # Replace each field with its displayed text.
    out, state = [], "text"
    pos = 0
    for m in re.finditer(r"<w:r[ >].*?</w:r>", header, flags=re.S):
        run = m.group(0)
        keep = True
        if 'w:fldCharType="begin"' in run:
            state, keep = "code", False
        elif 'w:fldCharType="separate"' in run:
            state, keep = "result", False
        elif 'w:fldCharType="end"' in run:
            state, keep = "text", False
        elif state == "code":
            keep = False
        out.append(header[pos:m.start()])
        if keep:
            out.append(run)
        pos = m.end()
    out.append(header[pos:])
    return "".join(out)


def main(template, out):
    with tempfile.TemporaryDirectory() as tmp:
        base = Path(tmp) / "base.docx"
        subprocess.run(
            ["pandoc", "-f", "markdown", "-o", str(base), "--reference-doc", template],
            input=b"x", check=True,
        )
        with zipfile.ZipFile(base) as zin, zipfile.ZipFile(out, "w", zipfile.ZIP_DEFLATED) as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "word/styles.xml":
                    data = fix_styles(data.decode("utf-8")).encode("utf-8")
                elif re.fullmatch(r"word/header\d+\.xml", item.filename):
                    data = fix_header(data.decode("utf-8")).encode("utf-8")
                zout.writestr(item, data)
    print("wrote", out)


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    main(sys.argv[1], sys.argv[2])
