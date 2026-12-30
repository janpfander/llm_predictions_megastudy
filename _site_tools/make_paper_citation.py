#!/usr/bin/env python3
"""Citation data of the paper for the page paper.qmd, written from the author block of the manuscript.

    python3 _site_tools/make_paper_citation.py [--doi 10.xxxx/yyyy --server PsyArXiv]

Reads (read only): the manuscript folder's manuscript.qmd (title, authors in order) and
emails/contacts/coauthors_all.csv (which part of a name is the family name). Only names go into the output.
Writes into the website folder:
    paper.bib                      BibTeX entry, shown on the page and offered for download
    paper.ris                      the same entry for Zotero, EndNote and others
    _site_tools/paper_meta.html    hidden citation tags for the head of paper.html (Zotero browser button, Google Scholar)
Without --doi the entry cites the page of the paper on the website. Run again with --doi once the preprint has one.
"""
import argparse, csv, html, re, sys
from datetime import date
from pathlib import Path

SITE = Path(__file__).resolve().parent.parent
MAIN = Path.home() / "git" / "llm_predictions_megastudy"
PAGE = "https://janpfander.github.io/llm_predictions_megastudy/paper.html"
PDF = "https://janpfander.github.io/llm_predictions_megastudy/manuscript.pdf"

ap = argparse.ArgumentParser()
ap.add_argument("--doi")
ap.add_argument("--server", default="PsyArXiv")
ap.add_argument("--date", default=date.today().isoformat(), help="date of this version, YYYY-MM-DD")
args = ap.parse_args()

src = (MAIN / "manuscript.qmd").read_text(encoding="utf-8")
front = src.split("\n---", 1)[0]
title = re.search(r'^title: "(.+)"$', front, re.M).group(1)
block = front[front.index("\nauthor:"):front.index("\ndate:")]
names = re.findall(r"^  - name: (.+)$", block, re.M)

family_names = {r["last_name"].strip() for r in csv.DictReader(open(MAIN / "emails/contacts/coauthors_all.csv", encoding="utf-8"))}
authors = []
for n in names:
    fam = max((f for f in family_names if n.endswith(" " + f)), key=len, default=None)
    if fam is None:
        sys.exit(f"no family name on record for: {n}")
    authors.append((fam, n[: -len(fam)].strip()))
if len(authors) != 62:
    print(f"note: {len(authors)} authors (62 on 2026-12-30)")

y, m, d = args.date.split("-")
url = f"https://doi.org/{args.doi}" if args.doi else PAGE

bib = ["@misc{pfander" + y + "manyteam,",
       f"  title = {{{title}}},",
       "  author = {" + " and ".join(f"{f}, {g}" for f, g in authors) + "},",
       f"  year = {{{y}}},",
       f"  month = {{{int(m)}}},"]
if args.doi:
    bib += [f"  publisher = {{{args.server}}},", f"  doi = {{{args.doi}}},"]
bib += ["  note = {Preprint},", f"  url = {{{url}}}", "}"]
(SITE / "paper.bib").write_text("\n".join(bib) + "\n", encoding="utf-8")

ris = ["TY  - UNPB", f"TI  - {title}"] + [f"AU  - {f}, {g}" for f, g in authors]
ris += [f"PY  - {y}", f"DA  - {y}/{m}/{d}", "M3  - Preprint"]
if args.doi:
    ris += [f"PB  - {args.server}", f"DO  - {args.doi}"]
ris += [f"UR  - {url}", f"L1  - {PDF}", "ER  - "]
(SITE / "paper.ris").write_text("\n".join(ris) + "\n", encoding="utf-8")

e = lambda s: html.escape(s, quote=True)
meta = [f'<meta name="citation_title" content="{e(title)}">']
meta += [f'<meta name="citation_author" content="{e(g + " " + f)}">' for f, g in authors]
meta += [f'<meta name="citation_publication_date" content="{y}/{m}/{d}">',
         f'<meta name="citation_pdf_url" content="{PDF}">',
         f'<meta name="citation_abstract_html_url" content="{PAGE}">']
if args.doi:
    meta += [f'<meta name="citation_doi" content="{e(args.doi)}">',
             f'<meta name="citation_publisher" content="{e(args.server)}">']
(SITE / "_site_tools" / "paper_meta.html").write_text("\n".join(meta) + "\n", encoding="utf-8")

print(f"{len(authors)} authors, title: {title}")
print("first and last:", authors[0], authors[-1])
print("written: paper.bib, paper.ris, _site_tools/paper_meta.html", "(with DOI)" if args.doi else "(no DOI yet, cites the website)")
