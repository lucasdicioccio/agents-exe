#!/usr/bin/env python3
"""Puts a link to the Sponsors page in the top navigation of every produced page.

    add_sponsors_link.py DIR

Kitchen-Sink writes that navigation itself, the same for every layout
(articles, documentation, glossary, topics, hashtags), and has no setting to
add an entry to it, so publish.sh runs this over what it produced. A page that
already has the link is left alone; a page without the navigation is an error.
"""
import pathlib
import sys

HOME = '<a href="/agents-exe/" class="home-link">Home</a>'
LINK = '<a href="/agents-exe/sponsors.html" class="sponsors-link">Sponsors</a>'


def main():
    failed = []
    for page in sorted(pathlib.Path(sys.argv[1]).rglob("*.html")):
        text = page.read_text(encoding="utf-8")
        if HOME + LINK in text:
            continue
        if text.count(HOME) != 1:
            failed.append(str(page))
            continue
        page.write_text(text.replace(HOME, HOME + LINK), encoding="utf-8")
    if failed:
        sys.exit("no Sponsors link added, navigation not found in: " + ", ".join(failed))


if __name__ == "__main__":
    main()
