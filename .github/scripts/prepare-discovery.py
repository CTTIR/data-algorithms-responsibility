"""Improve discovery in rendered HTML while preserving the original article markup."""

from pathlib import Path
from urllib.parse import urljoin, urlsplit, quote
from html import escape, unescape
from collections import Counter
import hashlib
import json
import re
import sys
from lxml import html, etree

HOMES = {
    "cttir/tutorials": (
        "R tutorials for statistics and bioinformatics | CTTIR",
        "Browse R tutorials by topic, from probability and statistical inference to bioinformatics and imaging. Find worked examples and code for your analysis.",
    ),
    "cttir/courses": (
        "Courses in statistics, imaging and research computing | CTTIR",
        "Choose a course in statistics, imaging or research computing. Follow weekly labs, work through examples in R and open the accompanying slides.",
    ),
    "cttir/website": (
        "CTTIR | Computational Trauma and Tissue Injury Research",
        "Explore trauma and tissue injury research, R packages, statistical methods, tutorials and courses from CTTIR.",
    ),
    "r-heller/website": (
        "R. Heller | Biomedical research, biostatistics and data science",
        "Explore R. Heller’s biomedical research, publications, software and teaching resources in biostatistics and data science.",
    ),
    "cttir/equilibria": (
        "Equilibria | Game theory tutorials and examples",
        "Explore game theory through examples, models and interactive tutorials in Equilibria.",
    ),
    "cttir/data-algorithms-responsibility": (
        "Data, Algorithms and Responsibility | CTTIR",
        "Explore lessons and exercises on data, algorithms and responsible decision making.",
    ),
}
HEADINGS = {
    "de": "Sprachlernmaterialien",
    "fr": "Ressources pour apprendre les langues",
    "en": "Language learning resources",
}
JUMP = {
    "de": "Zum Inhalt",
    "fr": "Aller au contenu",
    "en": "Skip to content",
    "es": "Saltar al contenido",
    "it": "Vai al contenuto",
    "pt": "Saltar para o conteúdo",
    "ja": "本文へ",
    "zh": "跳到正文",
    "ru": "Перейти к содержанию",
    "ar": "تخط إلى المحتوى",
    "pl": "Przejdź do treści",
    "nl": "Naar de inhoud",
    "tr": "İçeriğe geç",
}
LABEL = {
    "cttir": "CTTIR",
    "r-heller": "R. Heller",
    "boulingua": "Boulingua",
    "fonderie-dev": "Fonderie",
    "etabli-dev": "Établi",
}
LINKS = {
    "cttir/hypervideoR": {
        "guides/native-files.html": "articles/native-files.html",
        "guides/motion-and-regions.html": "articles/motion-and-regions.html",
    },
    "cttir/revstudR": {
        "development/"
        + k
        + ".html": "https://github.com/CTTIR/revstudR/blob/main/development/"
        + k
        + ".md"
        for k in ("ACTION-INDEX", "TEST-MATRIX")
    },
    "cttir/tbimagR": {
        "validation/README.html": "https://github.com/CTTIR/tbimagR/blob/main/validation/README.md"
    },
}


def clean(s):
    return " ".join(s.split()).strip(" ·|")


def text(e):
    return clean(e.text_content())


def short(s, limit=170):
    s = clean(s)
    if len(s) <= limit:
        return s
    stops = [m.end() for m in re.finditer(r"[.!?](?=\s)", s[:limit]) if m.end() > 65]
    return (
        s[: stops[-1]]
        if stops
        else s[: limit - 1].rsplit(" ", 1)[0].rstrip(" ,:–—-") + "…"
    )


def read(b):
    return html.fromstring(b, parser=html.HTMLParser(encoding="UTF-8", no_network=True))


def parts(b, url):
    t = read(b)
    x = t.xpath
    m = {
        i.get("name", i.get("property", "")).lower(): clean(i.get("content", ""))
        for i in x("//head/meta")
    }
    robots = m.get("robots", "").lower()
    if (
        b"var redirects =" in b[:2500]
        or "noindex" in robots
        or robots == "none"
        or x('//meta[translate(@http-equiv,"REFSH","refsh")="refresh"]')
        or re.search(
            r"(/404\.html$|/site_libs/|/libs/|/files/|_slides\.html$|/slides/|/search\.html$)",
            url,
        )
        or (b"window.location.replace(" in b[:5000] and len(text(t)) < 350)
    ):
        return None
    h = x("//main//h1") or x("//h1")
    title = clean((x("//head/title/text()") or [""])[0])
    lang = t.get("lang") or "en"
    body = (x("//main") or x('//*[@role="main"]') or x("//body") or [t])[0]
    para = []
    for p in body.iter("p"):
        if len(para) == 4:
            break
        if p.get("class") in ("author", "date", "subtitle", "version") or p.xpath(
            "ancestor::nav|ancestor::footer|ancestor::aside|ancestor::pre|ancestor::table|ancestor::header"
        ):
            continue
        v = text(p)
        if len(v) < 45 or re.search(
            r"(?:Last changed:|· Date:|^Copyright|^©|^Source:|^Published:|^Version \d|^DOI:|^https?://|^library\(|^This (?:page|site) uses cookies)",
            v,
            re.I,
        ):
            continue
        if not re.search(r"\w{3}", v) or v.count("=") > 3:
            continue
        para.append(v)
    anchor = x('//head/link[@rel="canonical"]/@href')
    alts = {}
    missing = []
    for img in x(
        '//img[not(@alt) and not(@aria-hidden="true") and not(@role="presentation")]'
    ):
        src = img.get("src", "")
        if not src or len(src) > 500:
            continue
        c = img.xpath("ancestor::figure[1]//figcaption")
        if c and text(c[0]):
            caption = re.sub(r"^(?:Figure\s+\d+[\.:]\s*)+", "", text(c[0]), flags=re.I)
            if caption:
                alts[src] = short(caption, 210)
        elif "quarto-cover-image" in img.get("class", ""):
            alts[src] = "Cover of Clinical Data Science in R"
        else:
            code = img.xpath("preceding::pre[1]")
            missing.append((src, text(code[0])[-600:] if code else ""))
    skips = any(
        "skip" in " ".join((a.get("class", ""), a.get("id", ""), text(a))).lower()
        or (body.get("id") and a.get("href") == "#" + str(body.get("id")))
        for a in x('//a[starts-with(@href,"#")]')[:6]
    )
    return dict(
        title=title,
        head=text(h[0]).rstrip("#").strip() if h else "",
        lang=lang,
        description=m.get("description", ""),
        para=para,
        canonical=anchor[0] if anchor else "",
        metas=m,
        bodyid=body.get("id", ""),
        hasmain=body.tag == "main",
        skips=skips,
        hasld=bool(x('//script[@type="application/ld+json"]')),
        alts=alts,
        missing=missing,
    )


def label(site):
    account, repo = site.split("/")
    return (
        LABEL.get(account, account)
        if repo == "website"
        else repo.replace("-in-r", " in R").replace("-", " ")
        if repo.endswith("-in-r")
        else repo
    )


def plan(site, base, records):
    titles = Counter(p["title"] for p in records.values())
    descriptions = Counter(p["description"] for p in records.values())
    for rel, p in records.items():
        lang = p["lang"].split("-")[0]
        u = base + quote(rel, safe="/-._~")
        title = p["title"]
        desc = p["description"]
        heading = p["head"]
        page = re.search(r"/page/(\d+)/$", "/" + rel)
        canonical = urljoin(u, p["canonical"]) if p["canonical"] else u
        if page and canonical == re.sub(r"page/\d+/$", "", u):
            canonical = u
        if rel == "" and site in HOMES:
            title, desc = HOMES[site]
        elif site == "cttir/tutorials" and rel in ("tutorials.html", "tutorials/"):
            title = (
                "All R tutorials by topic"
                if rel == "tutorials.html"
                else "Explore R tutorial topics"
            ) + " | CTTIR"
        elif site == "boulingua/ressources" and not heading:
            heading = HEADINGS.get(lang, HEADINGS["en"])
            p["add_heading"] = heading
            title = heading + " | Boulingua"
        elif title.startswith("#ressources") and heading:
            title = (
                heading + " | " + HEADINGS.get(lang, HEADINGS["en"]) + " · Boulingua"
            )
        elif (titles[title] > 1 or not title) and heading and not page:
            title = heading + " | " + label(site)
        if page:
            title += (
                " · "
                + {"de": "Seite", "fr": "Page", "en": "Page"}.get(lang, "Page")
                + " "
                + page[1]
            )
        if site == "cttir/tutorials":
            title = title.replace("#tutorials", "CTTIR tutorials")
        if site == "cttir/courses":
            title = title.replace("#courses", "CTTIR courses")
        if not title:
            title = heading or label(site)
        if desc and re.match(r"^.+?· Date: .*?Last changed: \d{4}-\d\d-\d\d ", desc):
            desc = desc.split("Last changed: ", 1)[1][10:].strip()
        if not desc or len(desc) > 230 or descriptions[desc] > 1 or len(desc) < 32:
            v = next(
                (
                    v
                    for v in p["para"]
                    if not re.match(
                        r"^(?:Use the menu|This (book|course) is|All rights reserved)",
                        v,
                    )
                ),
                None,
            )
            if v:
                desc = short(v)
            elif desc:
                desc = short(desc)
        if not desc:
            if rel == "LICENSE-text.html":
                desc = "License text and copyright information for " + label(site) + "."
            elif rel == "articles/":
                desc = (
                    "Browse the guides, examples and vignettes for " + label(site) + "."
                )
            elif rel == "reference/":
                desc = (
                    "Find functions, data and usage examples in the "
                    + label(site)
                    + " reference index."
                )
            elif rel == "news/":
                desc = "Review changes across releases of " + label(site) + "."
            elif rel.endswith("schedule.html"):
                desc = (
                    title.split(" – ")[0]
                    + " with lab sessions and links to teaching materials."
                )
            elif rel == "appendices/checklist.html":
                desc = "Check a contribution or revision against the editorial requirements for Clinical Data Science in R."
            elif rel == "references.html":
                desc = "Find the sources cited in Clinical Data Science in R."
            elif site == "cttir/pwa-quest":
                desc = "Complete a research questionnaire offline after the first visit and export the responses as a file or QR code."
        if desc and page:
            desc = short(title + " — " + desc)
        p.update(title=title, description=desc, canonical=canonical, url=u)
    dup = Counter(p["title"] for p in records.values())
    for rel, p in records.items():
        if dup[p["title"]] > 1 and rel:
            if rel.startswith(("track-e/", "track-gm/")):
                track = rel.split("/")[0].split("-")[-1].upper()
                p["title"] = "Track " + track + " · " + p["title"]
                continue
            context = " / ".join(
                v.replace("-", " ").replace("_", " ").removesuffix(".html")
                for v in rel.rstrip("/").split("/")[-2:]
            )
            p["title"] += " · " + context
    same = Counter(p["description"] for p in records.values())
    for p in records.values():
        d = p["description"]
        if d and same[d] > 1 and not d.startswith(p["title"]):
            p["description"] = short(p["title"] + " — " + d)


def tag_attributes(tag):
    return {
        m[1].lower(): unescape(
            m[2] if m[2] is not None else m[3] if m[3] is not None else m[4]
        )
        for m in re.finditer(
            r"""([:\w-]+)\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]+))""", tag
        )
    }


TAG = "(?:[^>\"']|\"[^\"]*\"|'[^']*')*>"


def tags(s, n, fn):
    return re.sub(
        r"<(?:" + n + r")\b" + TAG,
        lambda m: fn(m[0], tag_attributes(m[0])),
        s,
        flags=re.I,
    )


ROUTES = {
    "cttir/website": [
        ("Browse tutorials", "/tutorials/tutorials.html"),
        ("Choose a course", "/courses/"),
        ("Find an R package", "/website/software/"),
        ("Browse books", "/website/books/"),
    ],
    "r-heller/website": [
        ("Publications", "/website/publications/"),
        ("Research projects", "/website/projects/"),
        ("Books", "/website/books/"),
        ("Software", "/website/software/"),
    ],
    "cttir/tutorials": [
        ("All tutorials", "tutorials.html"),
        ("Choose a method", "decision-tree/"),
        ("Interactive examples", "shiny/"),
    ],
    "cttir/courses": [
        ("Find a lab", "overview.html"),
        ("View schedule", "schedule.html"),
        ("Set up R", "get_started.html"),
    ],
    "cttir/equilibria": [
        ("Find a tutorial", "tutorials.html"),
        ("Choose a model", "decision-tree/"),
        ("Interactive examples", "shiny/"),
    ],
}


def improve(site, rel, rest, meta, p):
    css = []
    if site in (
        "cttir/tutorials",
        "cttir/courses",
        "cttir/clinical-data-science-in-r",
        "cttir/clinical-data-science-in-r-course",
        "cttir/equilibria",
        "cttir/ressources",
        "cttir/data-algorithms-responsibility",
    ):
        css.append(""".quarto-light main :is(h3>a,h4>a,.related-item a,.kicker,.kicker p,h3.anchored,.card-title a){color:#155694!important}
.quarto-light main :is(blockquote,blockquote p,.header-section-number,.quarto-title-meta-heading,.quarto-title-meta-contents,.quarto-title-meta-heading+div){color:#404e5d!important;opacity:1!important}
body.quarto-light main :is(figcaption,caption,figcaption em,caption em,.table-caption, .quarto-float-caption){color:#404e5d!important;opacity:1!important}
.quarto-light main :is(h2,h3) a:hover,.quarto-light main .related-item a:hover{text-decoration:underline}
.quarto-light .navbar-toggler-icon{filter:none;opacity:1}
.quarto-light .navbar-toggler{color:#244969}
.quarto-light .navbar-toggler-icon{background-image:linear-gradient(currentColor,currentColor),linear-gradient(currentColor,currentColor),linear-gradient(currentColor,currentColor);background-size:80% 2px;background-position:50% 22%,50% 50%,50% 78%;background-repeat:no-repeat}
""")
    if site in ("cttir/website", "r-heller/website"):
        css.append(
            "body.colorscheme-light .footer a{color:#205d95} .footer a:focus-visible{outline:2px solid currentColor}.footer a{font-size:max(12px,1em)}"
        )
    if site == "cttir/clinical-data-science-in-r" and not rel:
        css.append(
            "main .table{table-layout:fixed;width:100%;overflow-wrap:anywhere}main .table td a{white-space:normal}"
        )
    if site == "cttir/equilibria" and not rel:
        css.append(
            "@media(max-width:540px){body #quarto-content>main#quarto-document-content.content{min-width:0!important;max-width:calc(100vw - 3.2rem)!important;width:100%!important;box-sizing:border-box!important;overflow-wrap:anywhere}body #quarto-content>main#quarto-document-content.content .grid{min-width:0;max-width:100%}main.content .card-grid{grid-template-columns:minmax(0,1fr)!important;max-width:100%;min-width:0}main.content .card-grid .card{min-width:0!important;width:100%!important;max-width:100%;overflow-wrap:anywhere}main .hero h1{font-size:clamp(1.7rem,8vw,2.4rem)}main .hero .kicker{white-space:normal}}"
        )
    if (
        site == "cttir/methods-in-r"
        and rel.startswith("read-")
        and "<h2" not in rest.split("<h3", 1)[0].split("<main", 1)[-1]
    ):
        # Keep the existing visual chapter numbering in the standalone reading.
        section = rest.split("<main", 1)
        if len(section) == 2:
            main = section[1].split("</main>", 1)
            if "<h2" not in main[0]:
                main[0] = re.sub(
                    r"<h([3-6])(?=[ >])",
                    lambda m: m[0] + ' aria-level="' + str(int(m[1]) - 1) + '"',
                    main[0],
                )
                rest = section[0] + "<main" + "</main>".join(main)
    if (
        site == "cttir/equilibria"
        and rel.startswith("tutorials/")
        and rel.endswith("/")
    ):
        rest = rest.replace(
            '<h3 class="no-anchor listing-title">',
            '<h3 aria-level="2" class="no-anchor listing-title">',
        )
    if site == "cttir/infercalcR":
        rest = re.sub(
            r'<h4 data-toc-skip class="author">([^<]+)</h4>',
            r'<div data-toc-skip class="author h4">\1</div>',
            rest,
        )
    if site == "cttir/scientometrics-in-r" and not rel:
        rest = rest.replace(
            '<a href="https://github.com/CTTIR/scientometrics-in-r" target="_blank"><img',
            '<a aria-label="Scientometrics in R on GitHub" href="https://github.com/CTTIR/scientometrics-in-r" target="_blank"><img',
        )
    if site == "cttir/bambamR":
        rest = re.sub(
            r'<a href="(#cb\d+-(\d+))"([^>]*)></a>',
            lambda m: (
                '<a aria-label="Link to code line '
                + m[2]
                + '" href="'
                + m[1]
                + '"'
                + m[3]
                + "></a>"
                if "aria-label" not in m[3]
                else m[0]
            ),
            rest,
        )
    if site == "cttir/ressources":
        meta.append(
            """<script>window.addEventListener("load",function(){for(const b of document.querySelectorAll(".aa-DetachedSearchButton:not([aria-label])"))b.setAttribute("aria-label","Search resources")})</script>"""
        )
    if site == "cttir/pwa-quest":
        rest = rest.replace(
            '<div id="root"></div>',
            '<div id="root"><main><h1>Research questionnaire</h1><p>Enable JavaScript to complete the questionnaire or export your responses. Load the app once before working offline.</p></main></div>',
        )
    if not rel and site == "cttir/tutorials" and p.get("lessons"):
        rest = re.sub(
            r"(<p>)[0-9]+ (?:PAGES|TUTORIALS)( · [0-9]+ TOPIC AREAS</p>)",
            lambda m: m[1] + str(p["lessons"]) + " TUTORIALS" + m[2],
            rest,
            count=1,
        )
    if not rel and site in ROUTES:
        items = "".join(
            '<a href="' + escape(href) + '">' + escape(title) + "</a>"
            for title, href in ROUTES[site]
        )
        nav = '<nav class="reading-paths" aria-label="Quick links">' + items + "</nav>"
        if site.endswith("/website"):
            rest = re.sub(r"(</h2>)", lambda m: m[1] + nav, rest, count=1)
        else:
            rest = re.sub(
                r'(<div class="lead">.*?</div>)',
                lambda m: m[1] + nav,
                rest,
                count=1,
                flags=re.S,
            )
        css.append(""".reading-paths{display:flex;flex-wrap:wrap;gap:8px;align-items:center;margin:20px auto 8px;max-width:530px;font-family:inherit}
.about .reading-paths{justify-content:center;max-width:430px}
nav.reading-paths a{box-sizing:border-box;display:inline-flex;align-items:center;justify-content:center;min-height:44px;padding:8px 14px;border:1px solid #9db5c8;border-radius:6px;color:#114567!important;background:#f6fafc;font-size:15px;line-height:1.35;font-weight:600;text-align:center;text-decoration:none}
nav.reading-paths a:first-child,nav.reading-paths a:hover{color:white!important;background:#144d73;border-color:#144d73}
nav.reading-paths a:focus-visible{outline:3px solid #c46b24;outline-offset:3px}
@media(max-width:490px){.about .reading-paths{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));max-width:350px}.about .reading-paths a{padding:9px 5px;font-size:14px}.reading-paths a{flex-grow:1}}
""")
    if css:
        meta.append("<style>" + "".join(css) + "</style>")
    return rest


def change(b, site, rel, p):
    src = b.decode("utf-8")
    if 'data-discovery="1"' in src:
        return b
    split = re.search(r"</head\s*>", src, re.I)
    if not split:
        raise ValueError("HTML head missing " + rel)
    head = src[: split.start()]
    rest = src[split.start() :]
    title = p["title"]
    desc = p["description"]
    u = p["canonical"]
    obj = {
        "@context": "https://schema.org",
        "@type": "WebPage",
        "url": u,
        "name": title,
        "inLanguage": p["lang"],
    }
    if desc:
        obj["description"] = desc
    fields = {"og:url": u, "og:title": title}
    if desc:
        fields.update({"description": desc, "og:description": desc})
    for k in ("twitter:title", "twitter:description"):
        if k in p["metas"] and (k.endswith("title") or desc):
            fields[k] = title if k.endswith("title") else desc

    def remove(t, a):
        if (
            a.get("rel", "").lower() == "canonical"
            or a.get("name", a.get("property", "")).lower() in fields
        ):
            return ""
        return t

    head = tags(head, "meta|link", remove)
    head = re.sub(
        r"<title(?:\s[^>]*)?>.*?</title>",
        lambda m: "<title>" + escape(title) + "</title>",
        head,
        count=1,
        flags=re.I | re.S,
    )
    meta = ['<link data-discovery="1" rel="canonical" href="' + escape(u) + '">']
    for k, v in fields.items():
        meta.append(
            "<meta "
            + ("property" if k.startswith("og:") else "name")
            + '="'
            + k
            + '" content="'
            + escape(v)
            + '">'
        )
    if not p["hasld"] and u == p["url"]:
        meta.append(
            '<script type="application/ld+json">'
            + json.dumps(obj, ensure_ascii=False, separators=(",", ":")).replace(
                "<", r"\u003c"
            )
            + "</script>"
        )
    if p["alts"]:

        def alt(t, a):
            v = p["alts"].get(a.get("src", ""))
            return '<img alt="' + escape(v) + '"' + t[4:] if v and "alt" not in a else t

        rest = tags(rest, "img", alt)
    if p.get("add_heading"):
        rest = re.sub(
            r"(<main\b[^>]*>)",
            lambda m: m[1] + "<h1>" + escape(p["add_heading"]) + "</h1>",
            rest,
            count=1,
            flags=re.I,
        )
    if not rel:
        for old, new in LINKS.get(site, {}).items():
            rest = rest.replace('href="' + old + '"', 'href="' + new + '"').replace(
                'href="' + old + "#", 'href="' + new + "#"
            )
    if p["hasmain"] and not p["skips"]:
        dest = p["bodyid"] or "reading-start"
        if not p["bodyid"]:
            rest = re.sub(
                r"<main\b", '<main id="reading-start"', rest, count=1, flags=re.I
            )
        jump = (
            '<a class="reading-jump skip-to-reading" href="#'
            + escape(dest)
            + '">'
            + JUMP.get(p["lang"].split("-")[0], "Skip to content")
            + "</a>"
        )
        rest = re.sub(
            r"(<body\b[^>]*>)", lambda m: m[1] + jump, rest, count=1, flags=re.I
        )
        meta.append(
            "<style>.reading-jump{position:fixed;inset:8px auto auto 8px;transform:translateY(-200%);z-index:2147483647;background:white;color:#12333c;padding:12px 18px;font:600 16px/1.5 system-ui}.reading-jump:focus{transform:none;outline:3px solid #006071}</style>"
        )
    rest = improve(site, rel, rest, meta, p)
    return (head + "\n" + "\n".join(meta) + "\n" + rest).encode()


def sitemap(records, existing=b""):
    ns = "http://www.sitemaps.org/schemas/sitemap/0.9"
    tree = etree.Element("{" + ns + "}urlset", nsmap={None: ns})
    old = {}
    if existing:
        root = etree.fromstring(
            existing, etree.XMLParser(no_network=True, resolve_entities=False)
        )
        if root.tag != "{" + ns + "}urlset":
            raise ValueError("Unexpected sitemap format")
        for x in root:
            loc = x.findtext("{" + ns + "}loc")
            if loc:
                loc = re.sub(r"/index.html$", "/", loc)
                old[loc] = x
    urls = {p["url"] for p in records.values() if p["canonical"] == p["url"]}
    for u in sorted(urls):
        if u in old:
            entry = old[u]
            entry.find("{" + ns + "}loc").text = u
            tree.append(entry)
        else:
            entry = etree.SubElement(tree, "{" + ns + "}url")
            etree.SubElement(entry, "{" + ns + "}loc").text = u
    for u, e in old.items():
        if not u.endswith(("/", ".html", ".htm")):
            tree.append(e)
    return etree.tostring(
        tree, xml_declaration=True, encoding="UTF-8", pretty_print=True
    )


def run(root, base):
    if not (root / "index.html").is_file():
        raise ValueError("Missing rendered index")
    site = urlsplit(base).hostname.split(".")[0] + "/" + urlsplit(base).path.strip("/")
    files = {}
    records = {}
    for f in sorted(root.rglob("*.html")):
        rel = f.relative_to(root).as_posix()
        if any(
            v.startswith(".")
            or v
            in (
                "site_libs",
                "libs",
                "node_modules",
                "_freeze",
                "_extensions",
                "pagefind",
            )
            or v.endswith("_files")
            for v in f.relative_to(root).parts
        ):
            continue
        if f.is_symlink() or not f.resolve().is_relative_to(root.resolve()):
            raise ValueError("Linked output")
        if rel.endswith("/index.html") or rel == "index.html":
            rel = rel[:-10]
        b = f.read_bytes()
        if not re.search(b"<html\\b", b[:10000], re.I) or not re.search(
            b"</head\\s*>", b, re.I
        ):
            continue
        p = parts(b, base + rel)
        if p:
            records[rel] = p
            files[rel] = f
    if site == "cttir/tutorials" and "" in records:
        records[""]["lessons"] = sum(
            bool(re.fullmatch(r"tutorials/[^/]+/[^/]+[.]html", q)) for q in records
        )
    if not records:
        raise ValueError("No pages")
    plan(site, base, records)
    if site == "cttir/courses":
        notes = json.loads(Path(__file__).with_name("figure-text.json").read_text())
        for p in records.values():
            for src, code in p["missing"]:
                note = notes.get(p["url"] + "#" + src, {})
                if hashlib.sha256(code.encode()).hexdigest() == note.get("code"):
                    p["alts"][src] = note["alt"]
    sm = root / "sitemap.xml"
    if sm.is_symlink():
        raise ValueError("Linked sitemap")
    old = sm.read_bytes() if sm.exists() else b""
    # Hugo multilingual builds keep per-language maps and the existing index.
    content = old if b"<sitemapindex" in old else sitemap(records, old)
    for rel, p in records.items():
        f = files[rel]
        b = f.read_bytes()
        changed = change(b, site, rel, p)
        if changed != b:
            f.write_bytes(changed)
    sm.write_bytes(content)
    print("Prepared", len(records), "pages for", site)


if __name__ == "__main__":
    run(Path(sys.argv[1]), sys.argv[2])
