"""Publish approved reading images in the final Pages output only."""
from pathlib import Path
import base64
import hashlib
import json
import os
import re
import sys
import zlib
from lxml import html
from reading_text import extract

HOST = re.compile(rb'(?:[\w.-]+\.)?met\.vgwort\.de', re.I)
ADDRESS = re.compile(r'https://vg[a-z0-9]{1,10}\.met\.vgwort\.de/na/([a-f0-9]{32})')
BODY = re.compile(rb'<body(?=[\s>])[^>]*>', re.I)
MAIN = re.compile(rb'<main(?=[\s>])[^>]*>', re.I)
BASE = 'https://cttir.github.io/data-algorithms-responsibility/'
NOTICE = 'impressum.html'


def require(valid, reason):
    if not valid:
        raise ValueError(reason)


def digest(value):
    return hashlib.sha256(value.encode('utf-8')).hexdigest()


def publish(folder, manifest, images):
    folder = folder.resolve(strict=True)
    require(manifest['site'] == BASE, 'Unexpected site')
    approved = manifest['readings']
    require(approved and len(approved) == len(images), 'Incomplete publication settings')
    require(len(set(images)) == len(images), 'Repeated image within a collection')
    require(all(ADDRESS.fullmatch(x) for x in images), 'Invalid publication image')
    files = {}
    for page in folder.rglob('*'):
        require(not page.is_symlink(), 'Unexpected symbolic link')
        if page.suffix.lower() not in {'.htm', '.html', '.xml', '.js', '.json', '.css'} or not page.is_file():
            continue
        rel = page.relative_to(folder).as_posix()
        require(not HOST.search(page.read_bytes()), 'Pre-existing counting address in ' + rel)
        if page.suffix == '.html':
            files[rel] = page
    updates = {}
    for (rel, record), image in zip(sorted(approved.items()), images):
        require(digest(image) == record['address_sha256'], 'Unexpected assignment for ' + rel)
        require(record['characters'] > 1800, 'Reading too short')
        if rel not in files:
            print('Reading no longer present:', rel)
            continue
        page = files[rel]
        data = page.read_bytes()
        url = BASE + rel.removesuffix('index.html') if rel.endswith('/index.html') else BASE + rel
        _, paragraphs, reason = extract(data, url)
        if reason or digest(' '.join(paragraphs)) != record['body_sha256']:
            print('Changed reading requires review:', rel)
            continue
        omit = set(record['omit'])
        text = ' '.join(sentence for i, p in enumerate(paragraphs)
                        for j, sentence in enumerate(re.split(r'(?<=[.!?])\s+(?=[A-Z0-9“‘])', p))
                        if f'{i}.{j}' not in omit)
        require(len(text) == record['characters'] and digest(text) == record['selection_sha256'],
                'Selection mismatch for ' + rel)
        require(len(MAIN.findall(data)) == 1, 'Expected one main element')
        require(len(BODY.findall(data)) == 1, 'Expected one body element')
        pos = BODY.search(data).end()
        require(re.fullmatch(r'[A-Za-z0-9._/-]+', rel), 'Unsafe reading path')
        tag = (
            '<noscript data-reading="' + url + '">'
            '<img src="' + image + '" width="1" height="1" alt="" loading="eager" fetchpriority="high" '
            'style="position:absolute;left:-9999px;width:1px;height:1px" '
            'referrerpolicy="strict-origin-when-cross-origin"></noscript>'
            '<script data-reading-load>(function(){'
            'var n=document.currentScript.previousElementSibling,t=document.createElement("template");'
            't.innerHTML=n.textContent;var img=t.content.querySelector("img");'
            'if(location.href.split("#")[0]===n.dataset.reading){'
            'img.referrerPolicy="no-referrer-when-downgrade";}'
            'n.after(img);})();</script>'
        ).encode()
        out = data[:pos] + tag + data[pos:]
        doc = html.fromstring(out, parser=html.HTMLParser(encoding='UTF-8', no_network=True, huge_tree=True))
        require(doc.xpath('//body/*[1][self::noscript][@data-reading]/img/@src') == [image] and len(HOST.findall(out)) == 1,
                'Unexpected image placement for ' + rel)
        require(any(NOTICE in h for h in doc.xpath('//a/@href')), 'Missing privacy link on ' + rel)
        updates[rel] = out
    for rel, data in updates.items():
        files[rel].write_bytes(data)
    print('Approved images applied:', len(updates), 'of', len(approved))
    return len(updates)


if __name__ == '__main__':
    plan = json.loads(Path(__file__).with_name('approved-readings.json').read_text(encoding='utf-8'))
    payload = base64.b64decode(os.environ['READING_IMAGES'], validate=True)
    publish(Path(sys.argv[1]), plan, json.loads(zlib.decompress(payload)))
