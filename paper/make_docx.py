"""Editable Word version of the paper.

Builds paper.docx from paper.tex, generated/macros.tex, generated/tab_*.tex and paper.aux
(run pdflatex twice first, so that paper.aux has the current numbers of sections, tables,
figures and equations). The Word file has the same text, numbers, tables, figures and
references as paper.pdf; macros, citations and cross-references are written out as plain text.

Usage, from the folder "paper":  python3 make_docx.py
Needs pandoc (3.x) and python-docx.
"""
import os
import re
import subprocess
import sys
import tempfile

from docx import Document
from docx.enum.section import WD_ORIENT
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Pt, Cm, RGBColor

HERE = os.path.dirname(os.path.abspath(__file__))
TEX = os.path.join(HERE, "paper.tex")
AUX = os.path.join(HERE, "paper.aux")
GEN = os.path.join(HERE, "generated")
FIG_DIR = os.path.normpath(os.path.join(HERE, "..", "resultados_EMBIGD_VIX_log_noVEN"))
OUT = os.path.join(HERE, "paper.docx")


def braced(s, i):
    """s[i] == '{': return (content, index after the closing brace)."""
    assert s[i] == "{", s[i:i + 40]
    depth, j = 0, i
    while True:
        c = s[j]
        if c == "\\":
            j += 2
            continue
        if c == "{":
            depth += 1
        elif c == "}":
            depth -= 1
            if depth == 0:
                return s[i + 1:j], j + 1
        j += 1


# ---------------- macros with the results ----------------
macros = {}
src = open(os.path.join(GEN, "macros.tex"), encoding="utf-8").read()
for m in re.finditer(r"\\newcommand\{\\([A-Za-z]+)\}", src):
    val, _ = braced(src, m.end())
    macros[m.group(1)] = val


def expand_macros(s):
    def rep(m):
        name = m.group(1)
        return macros[name] if name in macros else m.group(0)
    return re.sub(r"\\([A-Za-z]+)(?:\{\})?(?![A-Za-z])", rep, s)


# ---------------- numbers of sections, tables, figures, equations ----------------
labels = {}
for line in open(AUX, encoding="utf-8"):
    m = re.match(r"\\newlabel\{([^}]+)\}\{\{([^}]*)\}", line)
    if m:
        labels[m.group(1)] = m.group(2)

# ---------------- bibliography ----------------
tex = open(TEX, encoding="utf-8").read()
bib_start = tex.index(r"\begin{thebibliography}")
bib_end = tex.index(r"\end{thebibliography}")
bibtext = tex[bib_start:bib_end]
cite_info = {}
entries = []
for m in re.finditer(r"\\bibitem\[(.*?)\]\{([^}]+)\}(.*?)(?=\\bibitem\[|\Z)", bibtext, re.S):
    lab, key, body = m.group(1), m.group(2), m.group(3)
    mm = re.match(r"(.*)\((.*?)\)$", lab.strip())
    author = mm.group(1).replace("et~al.", "et al.").strip()
    cite_info[key] = (author, mm.group(2))
    entries.append(body.strip())


def cite(kind, keys, pre="", post=""):
    keys = [k.strip() for k in keys.split(",")]
    groups = []  # consecutive keys with the same author text are merged: Diebold and Yilmaz (2012, 2014)
    for k in keys:
        a, y = cite_info[k]
        if groups and groups[-1][0] == a:
            groups[-1][1].append(y)
        else:
            groups.append((a, [y]))
    if kind == "citet":
        out = "; ".join(f"{a} ({', '.join(ys)})" for a, ys in groups)
    else:
        out = "(" + (pre + " " if pre else "") + "; ".join(f"{a}, {', '.join(ys)}" for a, ys in groups) + (", " + post if post else "") + ")"
    return out


def expand_cites(s):
    pat = re.compile(r"\\(citet|citep)(?:\[([^\]]*)\])?(?:\[([^\]]*)\])?\{([^}]+)\}")

    def rep(m):
        kind, o1, o2, keys = m.groups()
        if o2 is not None:
            return cite(kind, keys, pre=o1 or "", post=o2 or "")
        return cite(kind, keys, post=o1 or "")
    return pat.sub(rep, s)


def expand_refs(s):
    s = re.sub(r"\\eqref\{([^}]+)\}", lambda m: "(" + labels[m.group(1)] + ")", s)
    return re.sub(r"\\ref\{([^}]+)\}", lambda m: labels[m.group(1)], s)


# ---------------- body ----------------
body = tex[tex.index(r"\begin{document}") + len(r"\begin{document}"):bib_start]
title_tex, _ = braced(tex, tex.index(r"\title") + len(r"\title"))
title = re.sub(r"\\\\\s*", " ", title_tex)
body = re.sub(r"(?m)^%.*$", "", body)                          # comment lines
body = body.replace(r"\maketitle", "").replace(r"\newpage", "").replace(r"\clearpage", "")
body = re.sub(r"\\tabinput\{([^}]+)\}", lambda m: open(os.path.join(HERE, m.group(1)), encoding="utf-8").read(), body)

# tables: caption with its number, table body, notes as a paragraph after the table
tables, figures = {}, {}


def table_repl(m):
    blk = m.group(0)
    cap_i = blk.index(r"\caption")
    cap, _ = braced(blk, cap_i + len(r"\caption"))
    lab = re.search(r"\\label\{([^}]+)\}", blk).group(1)
    tab = re.search(r"\\begin\{tabular\}.*?\\end\{tabular\}", blk, re.S).group(0)
    notes = re.search(r"\\begin\{tablenotes\}(.*?)\\end\{tablenotes\}", blk, re.S)
    notes = re.sub(r"\\footnotesize|\\item", "", notes.group(1)).strip() if notes else ""
    tid = f"TABLEMARK{len(tables) + 1:02d}"
    tables[tid] = {"label": lab, "number": labels[lab], "caption": cap, "tabular": tab, "notes": notes}
    return f"\n\n{tid}\n\n"


LANDSCAPE = set()
for blk in re.findall(r"\\begin\{landscape\}(.*?)\\end\{landscape\}", body, re.S):
    LANDSCAPE.update(re.findall(r"\\label\{(tab:[^}]+)\}", blk))
body = re.sub(r"\\begin\{landscape\}|\\end\{landscape\}", "", body)
body = re.sub(r"\\begin\{table\}.*?\\end\{table\}", table_repl, body, flags=re.S)


def figure_repl(m):
    blk = m.group(0)
    path = re.search(r"\\includegraphics(?:\[[^\]]*\])?\{([^}]+)\}", blk).group(1)
    cap, _ = braced(blk, blk.index(r"\caption") + len(r"\caption"))
    lab = re.search(r"\\label\{([^}]+)\}", blk).group(1)
    full = os.path.normpath(os.path.join(FIG_DIR, path))
    assert os.path.exists(full), full
    return f"\n\n\\includegraphics{{{full}}}\n\nFIGCAPTION Figure {labels[lab]}: {cap}\n\n"


body = re.sub(r"\\begin\{figure\}.*?\\end\{figure\}", figure_repl, body, flags=re.S)


# equations: number in brackets at the right
def eq_repl(m):
    lab = re.search(r"\\label\{([^}]+)\}", m.group(1)).group(1)
    math = re.sub(r"\\label\{[^}]+\}", "", m.group(1)).strip()
    return f"\n\n$$ {math} \\qquad ({labels[lab]}) $$\n\n"


body = re.sub(r"\\begin\{equation\}(.*?)\\end\{equation\}", eq_repl, body, flags=re.S)

# section headings with their numbers (letters after \appendix)
sec, sub, appendix = 0, 0, False
out_lines = []
for line in body.split("\n"):
    if line.strip() == r"\appendix":
        appendix, sec = True, 0
        continue
    m = re.match(r"\\(section|subsection)\{(.*?)\}(\\label\{[^}]+\})?\s*$", line.strip())
    if m:
        if m.group(1) == "section":
            sec += 1
            sub = 0
            num = chr(64 + sec) if appendix else str(sec)
            line = f"\\section*{{{num}~~{m.group(2)}}}"
        else:
            sub += 1
            num = (chr(64 + sec) if appendix else str(sec)) + f".{sub}"
            line = f"\\subsection*{{{num}~~{m.group(2)}}}"
    out_lines.append(line)
body = "\n".join(out_lines)
# check that the numbering reproduces the PDF's
for lab, num in labels.items():
    if lab.startswith("sec:"):
        assert re.search(r"\\(sub)?section\*\{" + re.escape(num) + r"~~", body), (lab, num)

body = re.sub(r"\\paragraph\{([^}]*)\}", r"\\textbf{\1}", body)
body = body.replace(r"\begin{abstract}", r"\textbf{Abstract}" + "\n\n").replace(r"\end{abstract}", "")
body = re.sub(r"\\medskip|\\noindent|\\centering", "", body)

body = expand_macros(expand_refs(expand_cites(body)))
for t in tables.values():
    for k in ("caption", "tabular", "notes"):
        t[k] = expand_macros(expand_refs(expand_cites(t[k])))
assert not re.search(r"\\(cite[tp]|ref|eqref)\{", body), "unresolved citation or reference"

# references: one paragraph per entry
refs = []
for e in entries:
    e = re.sub(r"\\newblock\s*", " ", e)
    e = re.sub(r"\\doi\{([^}]+)\}", r"\\href{https://doi.org/\1}{doi:\1}", e)
    refs.append(re.sub(r"\s+", " ", e).strip())
body += "\n\n\\section*{References}\n\n" + "\n\n".join("REFMARK " + r for r in refs) + "\n"

left = sorted(set(re.findall(r"\\([A-Z][A-Za-z]+)", body)) - {"Delta", "Sigma", "Psi", "Pr"})
assert not left, f"undefined macros: {left}"

preamble = r"""\documentclass{article}
\usepackage{amsmath}
\begin{document}
"""
work = tempfile.mkdtemp()
main_tex = os.path.join(work, "body.tex")
open(main_tex, "w", encoding="utf-8").write(preamble + body + "\n\\end{document}\n")
tmp_docx = os.path.join(work, "body.docx")
subprocess.run(["pandoc", main_tex, "-f", "latex", "-t", "docx", "-o", tmp_docx,
                "--metadata", f"title={title}"], check=True)

# ---------------- assemble and format with python-docx ----------------
doc = Document(tmp_docx)
st = {s_.name: s_ for s_ in doc.styles}
for name in ("Normal", "Body Text", "First Paragraph", "Compact", "Abstract", "Bibliography", "Footnote Text"):
    if name in st:
        s = st[name]
        s.font.name = "Times New Roman"
        s.font.size = Pt(10 if name == "Footnote Text" else 12)
        s.element.get_or_add_rPr().get_or_add_rFonts().set(qn("w:eastAsia"), "Times New Roman")
        s.paragraph_format.line_spacing = 1.0 if name == "Footnote Text" else 1.5
        s.paragraph_format.space_after = Pt(6)
for name, size in (("Title", 16), ("Heading 1", 14), ("Heading 2", 12)):
    s = st[name]
    s.font.name = "Times New Roman"
    s.font.size = Pt(size)
    s.font.bold = True
    s.font.italic = False
    s.font.color.rgb = RGBColor(0, 0, 0)
    rpr = s.element.get_or_add_rPr()
    rf = rpr.find(qn("w:rFonts"))
    if rf is None:
        rf = OxmlElement("w:rFonts")
        rpr.append(rf)
    for a in ("w:ascii", "w:hAnsi", "w:eastAsia", "w:cs"):
        rf.set(qn(a), "Times New Roman")
    for a in ("w:asciiTheme", "w:hAnsiTheme", "w:eastAsiaTheme", "w:cstheme"):
        if rf.get(qn(a)) is not None:
            del rf.attrib[qn(a)]
for sct in doc.sections:
    sct.page_height, sct.page_width = Cm(29.7), Cm(21.0)
    for side in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
        setattr(sct, side, Cm(2.54))

body_el = doc.element.body


def small_par(text_runs, size=9, italic=False, bold_prefix=None, align=None):
    p = doc.add_paragraph()
    if bold_prefix:
        r = p.add_run(bold_prefix)
        r.bold = True
        r.font.size = Pt(size)
    for t in text_runs:
        r = p.add_run(t)
        r.font.size = Pt(size)
        r.italic = italic
    p.paragraph_format.line_spacing = 1.0
    p.paragraph_format.space_after = Pt(4)
    if align is not None:
        p.alignment = align
    return p


def latex_inline_to_paragraph(latex, size):
    """Short text with inline math -> paragraph element converted by pandoc, font size set."""
    fn = os.path.join(work, "inline.tex")
    open(fn, "w", encoding="utf-8").write(preamble + latex + "\n\\end{document}\n")
    fd = os.path.join(work, "inline.docx")
    subprocess.run(["pandoc", fn, "-f", "latex", "-t", "docx", "-o", fd], check=True)
    d = Document(fd)
    ps = [p for p in d.paragraphs if p.text.strip() or p._p.xpath(".//m:oMath")]
    els = []
    for p in ps:
        for r in p.runs:
            r.font.size = Pt(size)
        for rpr in p._p.xpath(".//m:r"):
            pass
        p.paragraph_format.line_spacing = 1.0
        p.paragraph_format.space_after = Pt(4)
        els.append(p._p)
    return els


def set_cell_borders(table):
    """Three horizontal rules, as in booktabs."""
    tbl = table._tbl
    tblPr = tbl.tblPr
    borders = OxmlElement("w:tblBorders")
    for edge, val in (("top", "single"), ("bottom", "single"), ("left", "nil"), ("right", "nil"), ("insideH", "nil"), ("insideV", "nil")):
        e = OxmlElement(f"w:{edge}")
        e.set(qn("w:val"), val)
        e.set(qn("w:sz"), "8")
        e.set(qn("w:space"), "0")
        e.set(qn("w:color"), "000000")
        borders.append(e)
    old = tblPr.find(qn("w:tblBorders"))
    if old is not None:
        tblPr.remove(old)
    tblPr.append(borders)


GREEK = {"alpha": "α", "beta": "β", "mu": "μ", "phi": "ϕ", "omega": "ω", "rho": "ρ", "tau": "τ", "theta": "θ", "lambda": "λ",
         "sigma": "σ", "max": "max", "ln": "ln", "le": "≤", "ge": "≥", "times": "×"}
SUP = {"2": "²", "*": "*"}


def cell_text(c):
    """LaTeX of one table cell -> (plain text, italic)."""
    t = c.strip()
    italic = t.startswith(r"\textit{") or r"{\textit{" in t
    t = re.sub(r"\\multicolumn\{\d+\}\{[^}]*\}", "", t)
    t = re.sub(r"\{\\footnotesize\s*", "{", t)
    t = re.sub(r"\\(textit|textbf|emph|mathrm|mathit)\{", "{", t)
    t = t.replace(r"\quad", "    ").replace("--", "–").replace("~", " ").replace(r"\%", "%").replace(r"\&", "&")
    t = re.sub(r"\$-\$", "−", t)

    def math(m):
        x = m.group(1)
        x = re.sub(r"\\bar\{?\\?([a-z]+)\}?", lambda k: GREEK.get(k.group(1), k.group(1)) + "\u0304", x)
        x = re.sub(r"\\([A-Za-z]+)", lambda k: GREEK.get(k.group(1), k.group(1)), x)
        x = re.sub(r"\^\{?([0-9*])\}?", lambda k: SUP[k.group(1)], x)
        x = re.sub(r"_\{([^}]*)\}", r"\1", x).replace("_", "")
        x = x.replace("-", "−").replace("{", "").replace("}", "").replace(" ", "")
        return x
    t = re.sub(r"\$([^$]*)\$", math, t)
    t = t.replace("{", "").replace("}", "")
    assert "\\" not in t, ("unconverted LaTeX in a table cell", c)
    return t.strip(), italic


def split_top(s_, sep):
    """Split at sep outside braces."""
    out, depth, cur, k = [], 0, "", 0
    while k < len(s_):
        ch = s_[k]
        if ch == "\\" and s_[k:k + 2] in (r"\&", r"\%", r"\$", r"\{", r"\}"):
            cur += s_[k:k + 2]; k += 2; continue
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
        if depth == 0 and s_.startswith(sep, k):
            out.append(cur); cur = ""; k += len(sep); continue
        cur += ch; k += 1
    out.append(cur)
    return out


def parse_tabular(tab):
    spec_m = re.match(r"\\begin\{tabular\}\{(.*?)\}\s*\n", tab)
    spec = re.sub(r"\*\{(\d+)\}\{(\w+)\}", lambda m: m.group(2) * int(m.group(1)), spec_m.group(1))
    aligns = [ch for ch in spec if ch in "lcr"]
    inner = tab[spec_m.end():tab.rindex(r"\end{tabular}")]
    inner = re.sub(r"\\cmidrule(\([a-z]*\))?\{[^}]*\}", "", inner)
    inner = inner.replace(r"\toprule", "").replace(r"\bottomrule", "")
    rows, rule_after, gap_before = [], set(), set()
    for chunk in split_top(inner, r"\\"):
        if r"\midrule" in chunk:
            rule_after.add(len(rows) - 1)
            chunk = chunk.replace(r"\midrule", "")
        if r"\addlinespace" in chunk:
            gap_before.add(len(rows))
            chunk = chunk.replace(r"\addlinespace", "")
        if not chunk.strip():
            continue
        cells = []
        for c in split_top(chunk, "&"):
            mc = re.match(r"\s*\\multicolumn\{(\d+)\}\{([lcr])\}", c)
            txt, it = cell_text(c)
            cells.append({"text": txt, "italic": it, "span": int(mc.group(1)) if mc else 1, "align": mc.group(2) if mc else None})
        rows.append(cells)
    return aligns, rows, rule_after, gap_before


def border(cell, edge, sz):
    tcPr = cell._tc.get_or_add_tcPr()
    b = tcPr.find(qn("w:tcBorders"))
    if b is None:
        b = OxmlElement("w:tcBorders"); tcPr.append(b)
    e = OxmlElement(f"w:{edge}")
    e.set(qn("w:val"), "single"); e.set(qn("w:sz"), str(sz)); e.set(qn("w:space"), "0"); e.set(qn("w:color"), "000000")
    b.append(e)


AL = {"l": WD_ALIGN_PARAGRAPH.LEFT, "c": WD_ALIGN_PARAGRAPH.CENTER, "r": WD_ALIGN_PARAGRAPH.RIGHT}


def _col_text(r, k):
    j = 0
    for c in r:
        if j <= k < j + c["span"]:
            return c["text"] if c["span"] == 1 else ""
        j += c["span"]
    return ""


def build_table(t, width_cm, size):
    aligns, rows, rule_after, gap_before = parse_tabular(t["tabular"])
    ncol = len(aligns)
    for r in rows:                      # LaTeX allows rows with fewer cells than the column spec
        n = sum(c["span"] for c in r)
        assert n <= ncol, (t["label"], [c["text"] for c in r])
        r.extend({"text": "", "italic": False, "span": 1, "align": None} for _ in range(ncol - n))
    used = max(max(k for k in range(ncol) if any(_col_text(r, k) for r in rows)) + 1, 1)
    if used < ncol:                     # drop trailing columns that are empty in every row
        for r in rows:
            while sum(c["span"] for c in r) > used:
                last = r[-1]
                if last["span"] > 1:
                    last["span"] -= 1
                else:
                    assert not last["text"]; r.pop()
        aligns = aligns[:used]; ncol = used
    tbl = doc.add_table(rows=len(rows), cols=ncol)
    tbl.autofit = False
    lens = [4] * ncol
    for r in rows:
        k = 0
        for c in r:
            if c["span"] == 1:
                lens[k] = max(lens[k], len(c["text"]) + 2)
            k += c["span"]
    tot = sum(lens)
    widths = [Cm(width_cm * x / tot) for x in lens]
    for ri, r in enumerate(rows):
        k = 0
        for c in r:
            cell = tbl.cell(ri, k)
            if c["span"] > 1:
                cell = cell.merge(tbl.cell(ri, k + c["span"] - 1))
            par = cell.paragraphs[0]
            run = par.add_run(c["text"])
            run.font.size = Pt(size); run.font.name = "Times New Roman"; run.italic = c["italic"]
            par.alignment = AL[c["align"] or aligns[k]]
            pf = par.paragraph_format
            pf.line_spacing = 1.0; pf.space_after = Pt(0); pf.space_before = Pt(4 if ri in gap_before else 0)
            pf.keep_with_next = ri < len(rows) - 1          # keep the table on one page
            k += c["span"]
    for gc, w in zip(tbl._tbl.tblGrid.findall(qn("w:gridCol")), widths):
        gc.set(qn("w:w"), str(int(w.twips)))
    for tr in tbl._tbl.tr_lst:          # after merging, each tc spans gridSpan grid columns
        k = 0
        for tc in tr.tc_lst:
            span = tc.grid_span
            tc.width = sum(widths[k:k + span], Cm(0)) if span > 1 else widths[k]
            k += span
    hdr_end = min(rule_after) if rule_after else -1
    for ri, r in enumerate(rows):
        k = 0
        for c in r:
            cell = tbl.cell(ri, k)
            if ri == 0:
                border(cell, "top", 8)
            elif ri - 1 in rule_after:               # \midrule drawn as the top rule of the next row
                border(cell, "top", 4)
            if ri == len(rows) - 1:
                border(cell, "bottom", 8)
            elif ri < hdr_end and c["span"] > 1 and c["text"]:
                border(cell, "bottom", 4)
            k += c["span"]
    tblPr = tbl._tbl.tblPr
    lay = OxmlElement("w:tblLayout"); lay.set(qn("w:type"), "fixed"); tblPr.append(lay)
    jc = OxmlElement("w:jc"); jc.set(qn("w:val"), "center"); tblPr.append(jc)
    for ri, row in enumerate(tbl.rows):
        trPr = row._tr.get_or_add_trPr()
        trPr.append(OxmlElement("w:cantSplit"))
        if ri <= hdr_end:
            trPr.append(OxmlElement("w:tblHeader"))
    return tbl


def section_break(anchor, landscape):
    """Insert before anchor a paragraph that ends the current section, with the given orientation."""
    para = OxmlElement("w:p")
    pPr = OxmlElement("w:pPr")
    sect = deepcopy(doc.sections[-1]._sectPr)
    for ref in sect.findall(qn("w:headerReference")) + sect.findall(qn("w:footerReference")):
        sect.remove(ref)
    pg = sect.find(qn("w:pgSz"))
    w_, h_ = str(int(Cm(21.0).twips)), str(int(Cm(29.7).twips))
    if landscape:
        pg.set(qn("w:w"), h_); pg.set(qn("w:h"), w_); pg.set(qn("w:orient"), "landscape")
    else:
        pg.set(qn("w:w"), w_); pg.set(qn("w:h"), h_)
        if pg.get(qn("w:orient")) is not None:
            del pg.attrib[qn("w:orient")]
    pPr.append(sect); para.append(pPr)
    anchor.addprevious(para)


from copy import deepcopy
in_landscape = False
for p in list(doc.paragraphs):
    txt = p.text.strip()
    if txt in tables:
        t = tables[txt]
        land = t["label"] in LANDSCAPE
        if land and not in_landscape:
            section_break(p._p, landscape=False)
            in_landscape = True
        if not land and in_landscape:
            section_break(p._p, landscape=True)
            in_landscape = False
        width = 24.6 if land else 15.9
        ncol = len(parse_tabular(t["tabular"])[0])
        size = 8 if ncol > 6 else 9
        cap = latex_inline_to_paragraph(r"\textbf{Table " + t["number"] + ".} " + t["caption"], 10)
        tbl = build_table(t, width, size)
        anchor = p._p
        for el in cap:
            el.get_or_add_pPr().insert(0, OxmlElement("w:keepNext"))
            anchor.addprevious(el)
        anchor.addprevious(tbl._tbl)
        if t["notes"]:
            for el in latex_inline_to_paragraph(t["notes"], 9):
                anchor.addprevious(el)
        anchor.getparent().remove(anchor)
    elif txt.startswith("FIGCAPTION "):
        for r in p.runs:
            r.font.size = Pt(10)
        # drop the marker, set "Figure n:" in bold
        first = True
        for r in p.runs:
            if "FIGCAPTION " in r.text:
                r.text = r.text.replace("FIGCAPTION ", "")
        p.paragraph_format.line_spacing = 1.0
        p.paragraph_format.space_after = Pt(12)
        m = re.match(r"(Figure \d+:)", p.text)
        if m and p.runs and p.runs[0].text.startswith(m.group(1)):
            r0 = p.runs[0]
            rest = r0.text[len(m.group(1)):]
            r0.text = m.group(1)
            r0.bold = True
            new = r0._r.__copy__() if False else None
            from copy import deepcopy
            nr = deepcopy(r0._r)
            r0._r.addnext(nr)
            from docx.text.run import Run
            nrun = Run(nr, p)
            nrun.text = rest
            nrun.bold = False
    elif txt.startswith("REFMARK "):
        for r in p.runs:
            if "REFMARK " in r.text:
                r.text = r.text.replace("REFMARK ", "")
        pf = p.paragraph_format
        pf.left_indent = Cm(1.0)
        pf.first_line_indent = Cm(-1.0)
        pf.line_spacing = 1.0
        pf.space_after = Pt(6)
        for r in p.runs:
            r.font.size = Pt(11)

if in_landscape:
    ref_head = [p for p in doc.paragraphs if p.text.strip() == "References"][0]
    section_break(ref_head._p, landscape=True)

# images: fit the text width and centre them
for p in doc.paragraphs:
    for inl in p._p.xpath(".//wp:inline"):
        ext = inl.find(qn("wp:extent"))
        cx, cy = int(ext.get("cx")), int(ext.get("cy"))
        maxw = int(Cm(15.9))
        if cx > maxw:
            ext.set("cy", str(int(cy * maxw / cx)))
            ext.set("cx", str(maxw))
            for e in inl.xpath(".//a:ext"):
                e.set("cx", str(maxw))
                e.set("cy", str(int(cy * maxw / cx)))
        p.alignment = WD_ALIGN_PARAGRAPH.CENTER

left_markers = [p.text for p in doc.paragraphs if re.search(r"TABLEMARK|FIGCAPTION|REFMARK", p.text)]
assert not left_markers, left_markers
assert len(doc.tables) == len(tables), (len(doc.tables), len(tables))
doc.save(OUT)
print(f"{OUT}: {len(doc.tables)} tables, {len(figures) or body.count('includegraphics')} figures, {len(refs)} references")
