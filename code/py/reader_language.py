"""Disease names at the presentation boundary; source keys and calculations stay intact."""
import re
import textwrap

def readable(value):
    s=str(value)
    # Definitions of the shorthand are redundant after the shorthand is expanded.
    s=re.sub(r'A01: typhoid(?: and |/)paratyphoid(?: codes)?(?:,? without laboratory confirmation)?[.;]?', '', s)
    s=re.sub(r'A09: unspecified gastroenteritis[.;]?', '', s)
    s=s.replace('A01 includes typhoid and paratyphoid;', 'Claims do not establish laboratory confirmation;')
    s=s.replace('A01 includes typhoid and paratyphoid.', 'Claims do not establish laboratory confirmation.')
    s=s.replace('A01 (typhoid/paratyphoid)', 'Typhoid/paratyphoid')
    s=s.replace('enteric: A01-A09', 'enteric: intestinal infections excluding cholera')
    s=s.replace('Enteric: A01-A09', 'Enteric: intestinal infections excluding cholera')
    s=s.replace('A01-A09 overlap', 'overlap with unspecified gastroenteritis')
    s=s.replace('A01-A09', 'enteric infections')
    s=s.replace('A01.1-A01.4', 'paratyphoid subcodes')
    s=s.replace('A01.0', 'typhoid-specific code')
    s=s.replace('A02-A08: other specified enteric', 'Other specified intestinal infections')
    s=s.replace('A02-A08', 'other specified intestinal infections')
    s=re.sub(r'\bA00\b', 'cholera', s)
    s=re.sub(r'\bA09\b(?!\.csv)', 'unspecified gastroenteritis', s)
    s=re.sub(r'\bA01\b(?!\.csv)', 'typhoid/paratyphoid', s)
    s=s.replace('typhoid/paratyphoid: typhoid/paratyphoid', 'Typhoid/paratyphoid')
    s=s.replace('unspecified gastroenteritis: unspecified gastroenteritis', 'Unspecified gastroenteritis')
    s=s.replace('any-typhoid/paratyphoid', 'typhoid/paratyphoid')
    s=re.sub(r'(?<=[.;]) {2,}', ' ', s)
    if s.startswith('typhoid/paratyphoid'):s='T'+s[1:]
    if s.startswith('unspecified gastroenteritis'):s='U'+s[1:]
    if s.startswith('other specified intestinal infections'):s='O'+s[1:]
    return s

def readable_figure(fig):
    from matplotlib.text import Text, Annotation
    for item in fig.findobj(match=Text):
        original=item.get_text()
        new=readable(original)
        if new!=original:
            item.set_text('\n'.join(textwrap.wrap(new,27)) if isinstance(item,Annotation) and len(new)>38 and '\n' not in new else new)
    for ax in fig.axes:
        for which in ('x','y'):
            labels=ax.get_xticklabels() if which=='x' else ax.get_yticklabels()
            old=[t.get_text() for t in labels]
            new=[readable(t) for t in old]
            if which=='x':new=['\n'.join(textwrap.wrap(t.replace('\n',' '),19)) if any(w in t.lower() for w in ('typhoid','gastroenteritis','intestinal')) else t for t in new]
            if new!=old:
                if which=='x':ax.set_xticks(ax.get_xticks(),new)
                else:ax.set_yticks(ax.get_yticks(),new)
        leg=ax.get_legend()
        if leg:
            labels=[readable(t.get_text()).replace('\n',' ') for t in leg.get_texts()]
            if any('typhoid' in t.lower() for t in labels):
                compact={'Typhoid/paratyphoid':'Typhoid /\nparatyphoid','typhoid/paratyphoid':'Typhoid /\nparatyphoid','Other specified intestinal infections':'Other specified\ninfections','other specified intestinal infections':'Other specified\ninfections','Unspecified gastroenteritis':'Unspecified\ngastroenteritis','unspecified gastroenteritis':'Unspecified\ngastroenteritis'}
                labels=[compact.get(t,'\n'.join(textwrap.wrap(t,22))) for t in labels]
                ax.legend(leg.legend_handles,labels,loc='upper left',bbox_to_anchor=(0,1),frameon=False,ncol=len(labels),fontsize=11.7,handlelength=1.15,handletextpad=.45,columnspacing=.85)
            else:
                for t in leg.get_texts():
                    if len(t.get_text())>22:t.set_text('\n'.join(textwrap.wrap(t.get_text(),23)))
    return fig

def readable_html(source):
    from bs4 import BeautifulSoup, Comment
    soup=BeautifulSoup(source,'html.parser')
    for node in list(soup.find_all(string=True)):
        if isinstance(node,Comment) or node.find_parent(['script','style','pre','code']):continue
        text=str(node)
        if not re.search(r'\bA0[0129]',text):continue
        # Analytical source identifiers are distinct from the diagnostic shorthand.
        # Headings, captions and the result tabs start with a result id (A01., F02.) that is not a diagnosis code.
        if node.parent.name in ('h1','h2','h3','caption','figcaption') or node.find_parent(class_='nav-tabs'):
            m=re.match(r'(\s*(?:Table |Figure )?[A-Z]\d{2}\.\s+)(.*)',text,re.S)
            if m:node.replace_with(m[1]+readable(m[2]));continue
        if node.parent.name in ('td','th'):
            table=node.find_parent('table')
            cell=node.find_parent(['td','th']);row=cell.find_parent('tr')
            cells=row.find_all(['td','th'],recursive=False)
            headers=table.select('thead th') if table else []
            idx=cells.index(cell)
            if idx<len(headers) and headers[idx].get_text(strip=True).lower() in ('code','id'):continue
        node.replace_with(readable(text))
    for el in soup.select('[aria-label], [alt]'):
        for key in ('aria-label','alt'):
            if key in el.attrs:el[key]=readable(el[key])
    return str(soup)
