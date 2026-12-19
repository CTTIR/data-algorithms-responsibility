"""PortalStack text screening for individual published pages."""
import re
import unicodedata
from urllib.parse import unquote,urljoin
from lxml import html

DROP=set('a script style noscript template nav header footer aside form button dialog figure figcaption table ol ul li dl dt dd pre code kbd samp svg math iframe canvas blockquote q sup sub textarea audio video picture option h1 h2 h3 h4 h5 h6'.split())
NONPROSE=re.compile(r'^(?:bibliography|references?|refs|ref-.+|footnotes?|footnote-ref|sidenote|csl-.+|citation|toc|caption|quarto-title.*|page-footer.*|sidebar|menu|nav[-_](?:list|links|menu|items?|tools|tabs)|breadcrumb.*|feedback|meta|byline|author|date|copyright|license|legal|related.*|visually-hidden|sr-only|hidden|math|mathjax|katex.*|code-.+|sourcecode|cell-output.*|highlight|listing.+|pagination|downloads?|cookie.*|search.*|tool-bar|comments?)$',re.I)
BLOCKS=re.compile(r'^(?:(?:sec-)?(?:\d+-)?)?(?:404|privacy|legal|imprint|datenschutz|impressum|terms|tag[s]?|categor(?:y|ies)|search|colophon|license.*|authors?|about-the-author|acknowledg[e]?ments|edition-notes|chapter-register|references?|bibliography|index-of-.+|glossary|notation|citing(?:-this-guide)?(?:-1)?|copyright|sitemap|overview|publications|software|news|changelog|faq)$',re.I)
CSS_HIDE=re.compile(r'(?:^|;)(?:display:none|visibility:(?:collapse|hidden)|opacity:0(?:\.0+)?)(?:!important)?(?:;|$)')
def require(ok,why):
    if not ok: raise ValueError(why)
def norm(s):
    return ' '.join(unicodedata.normalize('NFC',re.sub('[\u00ad\u200b-\u200f\ufeff]','',s)).split())
def excluded(n):
    a=n.attrib
    return (n.tag in DROP or 'hidden' in a or 'inert' in a or a.get('aria-hidden','').lower()=='true'
            or a.get('role','') in {'navigation','banner','contentinfo','complementary','search','doc-bibliography','doc-endnotes'}
            or 'data-exclude-editorial' in a or 'data-generated' in a or 'data-ai-generated' in a
            or CSS_HIDE.search(re.sub(r'\s+','',a.get('style','').lower()))
            or any(NONPROSE.match(t) for t in (a.get('id','')+' '+a.get('class','')).split()))
def extract(src,base):
    require(html is not None,'lxml fehlt')
    doc=html.fromstring(src,parser=html.HTMLParser(encoding='UTF-8',no_network=True,recover=True,remove_comments=True))
    title=norm(doc.xpath('string(//title)') or doc.xpath('string(//h1)'))[:220]
    if re.search(r'vgwort\.de/|[0-9a-f]{32}',title,re.I):title='[geschützt]'
    if doc.xpath('//meta[translate(@http-equiv,"REFSH","refsh")="refresh"]'):return title,[],'redirect'
    canonical=doc.xpath('//link[contains(concat(" ",normalize-space(@rel)," ")," canonical ")]/@href')
    def key(u):return unquote(u.split('#')[0]).removesuffix('index.html').rstrip('/')
    if len(canonical)>1 or (canonical and key(urljoin(base,canonical[0]))!=key(base)):return title,[],'alias'
    scopes=doc.xpath('//*[@data-editorial-body]') or doc.xpath('//main|//*[@role="main"]')
    if not scopes:scopes=doc.xpath('//article') or doc.xpath('//*[@id="content" or @id="quarto-document-content"]')
    if len(scopes)!=1:return title,[],'bereich_unbestimmt'
    root=scopes[0]
    if any(excluded(x) for x in [root,*root.iterancestors()]):return title,[],'ausgeblendet'
    if root.xpath('.//*[@data-ai-generated]'):return title,[],'herkunft_klaeren'
    if len(root.xpath('.//article'))>1:return title,[],'mehrere_texte'
    for element in root.xpath('.//*[@class]'):
        if set(element.get('class').split()) & {'example-lab','example-code','related-tutorials','cell-output','cell-output-display','cell-output-stdout'}:
            element.set('data-exclude-editorial','')
    for node in list(root.iterdescendants()):
        if excluded(node) and node.getparent() is not None:
            node.tail=' '+(node.tail or '')
            node.drop_tree()
    paragraphs=[]
    for p in root.iter('p'):
        s=norm(re.sub(r'https?://\S+|\$[^$\n]+\$|\\\(.*?\\\)',' ',p.text_content()))
        if len(s)<35 or len(re.findall(r'[^\W\d_]{2,}',s))<5:continue
        if sum(ch.isalpha() for ch in s)<len(s)*.47:continue
        if s not in paragraphs:paragraphs.append(s)
    return title,paragraphs,''
