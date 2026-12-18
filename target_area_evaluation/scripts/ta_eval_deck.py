# Slide deck on missed buildings and target areas, following the sections and wording of the final report.
# Maps: ta_eval_deck_maps.R and ta_eval_deck_maps2.R. Writes a rebuild copy, so a deck edited by hand is never overwritten.
import csv, os, sys
from pptx import Presentation
from pptx.util import Inches as I, Pt
from pptx.dml.color import RGBColor as C
from pptx.enum.shapes import MSO_SHAPE as SH
from pptx.enum.text import PP_ALIGN as AL, MSO_ANCHOR as AN
from pptx.chart.data import CategoryChartData
from pptx.enum.chart import XL_CHART_TYPE as XT, XL_LABEL_POSITION as LP
from PIL import Image
D = os.path.dirname(os.path.dirname(os.path.abspath(__file__))).replace('\\', '/') + '/../vaccine_buddy/data/gts_data/ta_eval_stage3/deck/'
H=C.from_string; NAVY,INK,GR,VIS,MISS,RED,WH,EDGE,GOLD=map(H,('1F3B5C','333333','666666','35C8FF','FFE100','FF1238','FFFFFF','8A97A8','D99A00'))
C5=('FFFFB2','FECC5C','FD8D3C','F03B20','99000D')
p=Presentation(); p.slide_width,p.slide_height=I(13.333),I(7.5); L=p.slide_layouts[5]
t=[s for s in L.placeholders if s.placeholder_format.idx==0][0]; t.left,t.top,t.width,t.height=I(.5),I(.42),I(12.33),I(.85); t.text_frame.vertical_anchor=AN.MIDDLE; t.text_frame.word_wrap=True; t.text_frame.margin_left=0
for s in list(L.placeholders):
    if s.placeholder_format.idx!=0: s._element.getparent().remove(s._element)
def runs(f,items,size,color,bold,al,gap=0):
    for i,r in enumerate(items if isinstance(items,list) else [items]):
        q=f.paragraphs[0] if i==0 else f.add_paragraph(); q.alignment=al; q.space_after=Pt(gap); u=q.add_run(); u.text=r; u.font.size=Pt(size); u.font.bold=bold; u.font.color.rgb=color; u.font.name='Calibri'
def text(sl,x,y,w,h,s,size=18,color=INK,bold=False,al=AL.LEFT,an=AN.TOP,gap=0):
    b=sl.shapes.add_textbox(I(x),I(y),I(w),I(h)); f=b.text_frame; f.word_wrap=True; f.vertical_anchor=an; f.margin_left=f.margin_right=f.margin_top=f.margin_bottom=0; runs(f,s,size,color,bold,al,gap); return b
def slide(title,notes):
    s=p.slides.add_slide(L); s.shapes.title.text_frame.text=title; q=s.shapes.title.text_frame.paragraphs[0]; q.alignment=AL.LEFT; f=q.runs[0].font; f.size=Pt(32); f.bold=True; f.name='Calibri'; f.color.rgb=NAVY; s.notes_slide.notes_text_frame.text=notes; return s
def box(sl,x,y,w,h,fill=None,shape=SH.RECTANGLE,line=None,lw=.75):
    b=sl.shapes.add_shape(shape,I(x),I(y),I(w),I(h)); b.shadow.inherit=False
    if fill is None: b.fill.background()
    else: b.fill.solid(); b.fill.fore_color.rgb=fill
    if line is None: b.line.fill.background()
    else: b.line.color.rgb=line; b.line.width=Pt(lw)
    return b
def panel(sl,x,y,w,h,head):   # boxed panel with a filled header
    box(sl,x,y,w,h,WH,line=NAVY,lw=1.5); b=box(sl,x,y,w,.5,NAVY,line=NAVY,lw=1.5); f=b.text_frame; f.vertical_anchor=AN.MIDDLE; f.margin_left=I(.15); f.margin_top=f.margin_bottom=0; runs(f,head,18,WH,True,AL.LEFT)
def key(sl,x,y,label,fill,dot=False,w=3.4,size=14):
    box(sl,x,y+.03,.2,.2,H(fill) if isinstance(fill,str) else fill,SH.OVAL if dot else SH.RECTANGLE,H('555555')); text(sl,x+.28,y,w,.28,label,size)
def pic(sl,f,x,y,w,alt,h=None):   # fills w x h by cropping, never stretches
    fn=D+'figs/'+f+'.png'; q=sl.shapes.add_picture(fn,I(x),I(y),width=I(w)); q._element.nvPicPr.cNvPr.set('descr',alt)
    if h:
        iw,ih=Image.open(fn).size; r=(w/h)/(iw/ih)
        if r>1: q.crop_top=1-1/r   # keep the bottom left corner, where the scale bar is
        else: q.crop_right=1-r
        q.width,q.height=I(w),I(h)
    return q
def bars(sl,x,y,w,h,cats,vals,colors,xt=None,top=None):
    cd=CategoryChartData(); cd.categories=cats; cd.add_series('Percent',vals); ch=sl.shapes.add_chart(XT.COLUMN_CLUSTERED,I(x),I(y),I(w),I(h),cd).chart; ch.has_legend=False; ch.has_title=False; ch.font.size=Pt(14); ch.font.name='Calibri'; ch.font.color.rgb=INK
    v=ch.value_axis; v.visible=False; v.has_major_gridlines=False; v.minimum_scale=0; v.maximum_scale=top or max(vals)*1.15; a=ch.category_axis; a.format.line.color.rgb=EDGE; a.tick_labels.font.size=Pt(14)
    if xt: a.has_title=True; a.axis_title.text_frame.text=xt; f=a.axis_title.text_frame.paragraphs[0].runs[0].font; f.size=Pt(14); f.bold=False; f.name='Calibri'; f.color.rgb=INK
    g=ch.plots[0]; g.gap_width=45; g.has_data_labels=True; d=g.data_labels; d.number_format='0"%"'; d.number_format_is_linked=False; d.position=LP.OUTSIDE_END; d.font.size=Pt(18); d.font.bold=True
    for i,c in enumerate(colors): pt=g.series[0].points[i].format.fill; pt.solid(); pt.fore_color.rgb=c

from lxml import etree
from pptx.enum.chart import XL_LEGEND_POSITION as LG, XL_TICK_LABEL_POSITION as TL, XL_TICK_MARK as TM
from pptx.oxml.ns import qn
G2 = D + '../../ta_eval_stage2/'; G3 = D + '../grading/'
rd = lambda f: list(csv.DictReader(open(f, encoding='utf-8-sig')))
BLUE = H('2B7BBA'); GRAY = H('9A9A9A'); PALE = H('EAF0F6'); TV = H('5FD9B8'); TN = H('A561F0'); W3, G3x = 3.98, .195; W, G = 2.95, .177; SEC = ''


def S(title, notes, sec=None):
    global SEC
    if sec is not None: SEC = sec
    s = slide(title, notes); s.shapes.title.text_frame.paragraphs[0].runs[0].font.size = Pt(30)
    text(s, .5, .2, 12.33, .3, SEC, 14, GR)
    return s


def paras(s, x, y, w, h, items, size=18, gap=10): return text(s, x, y, w, h, items, size, gap=gap)


def hbar(sl, x, y, w, h, cats, vals, colors, mx, fmt='0"%"', size=14, lab=None, gap=40):
    cd = CategoryChartData(); cd.categories = cats; cd.add_series('Percent', vals)
    ch = sl.shapes.add_chart(XT.BAR_CLUSTERED, I(x), I(y), I(w), I(h), cd).chart; ch.has_legend = False; ch.has_title = False; ch.font.size = Pt(size); ch.font.name = 'Calibri'; ch.font.color.rgb = INK
    v = ch.value_axis; v.visible = False; v.has_major_gridlines = False; v.minimum_scale = 0; v.maximum_scale = mx
    a = ch.category_axis; a.reverse_order = True; a.format.line.color.rgb = EDGE; a.tick_labels.font.size = Pt(size)
    g = ch.plots[0]; g.gap_width = gap; g.has_data_labels = True; d = g.data_labels; d.number_format = fmt; d.number_format_is_linked = False; d.position = LP.OUTSIDE_END; d.font.size = Pt(lab or size); d.font.bold = True
    for i, c in enumerate(colors): q = g.series[0].points[i].format.fill; q.solid(); q.fore_color.rgb = c


def table(sl, x, y, widths, rows, rh=.45, size=16, hl=None, fills=None, hsize=None):
    T = sl.shapes.add_table(len(rows), len(widths), I(x), I(y), I(sum(widths)), I(rh * len(rows))).table; T.horz_banding = False
    for j, w in enumerate(widths): T.columns[j].width = I(w)
    for i, r in enumerate(rows):
        T.rows[i].height = I(rh)
        for j, v in enumerate(r):
            c = T.cell(i, j); c.margin_top = c.margin_bottom = I(.03); c.margin_left = c.margin_right = I(.08); c.vertical_anchor = AN.MIDDLE
            fl = (fills or {}).get((i, j)); c.fill.solid(); c.fill.fore_color.rgb = PALE if i == 0 else (fl or (H('FFF3C4') if i == hl else WH))
            q = c.text_frame.paragraphs[0]; q.alignment = AL.LEFT if j == 0 else AL.CENTER; u = q.add_run(); u.text = v
            u.font.size = Pt((hsize or size) if i == 0 else size); u.font.name = 'Calibri'; u.font.bold = i == 0 or i == hl; u.font.color.rgb = WH if fl is not None and sum(fl) < 420 else INK


def border_key(s, x, y, label, w=3): box(s, x - .03, y, .26, .26, line=H('555555')); box(s, x, y + .03, .2, .2, H('77705F'), line=WH, lw=1.5); text(s, x + .35, y, w, .28, label, 16)


def keys(s, y, L):
    x = .5
    for l, c, d, w in L:
        if c == 'border': border_key(s, x, y, l, w)
        else: key(s, x, y, l, c, d, size=16, w=w)
        x += w


def pair(s, fs, ttl, ks, alts, foot):   # number map beside percentage map
    for x, f, h, k, a in zip((.5, 6.79), fs, ttl, ks, alts):
        panel(s, x, 1.45, 6.04, 4.95, h); iw, ih = Image.open(D + 'figs/' + f + '.png').size; w = min(5.8, 3.75 * iw / ih); pic(s, f, x + (6.04 - w) / 2, 2.07, w, a)
        st = [.1, .9, 2.02, 3.24, 4.76] if max(map(len, k)) > 7 else [.15 + i * 1.17 for i in range(5)]
        for i, l in enumerate(k): key(s, x + st[i], 5.97, l, C5[i], w=1.3, size=12 if len(k[3]) > 11 else 13)
    text(s, .5, 6.55, 10.1, .7, foot, 18); key(s, 10.95, 6.59, 'District border', 'FFFFFF', size=16, w=1.9)


# 1 title
s = p.slides.add_slide(L); pic(s, 'step_result', 6.4, 0, 6.933, 'Visited and missed buildings in one block of Wadajir', 7.5); box(s, 0, 0, 6.4, 7.5, NAVY)
q = s.shapes.title; q.left, q.top, q.width, q.height = I(.6), I(1.5), I(5.4), I(2.9); s.shapes._spTree.append(q._element)
q.text_frame.text = 'Where polio vaccination teams missed buildings, and how to set target areas for the next campaign'; q.text_frame.vertical_anchor = AN.BOTTOM
z = q.text_frame.paragraphs[0]; z.alignment = AL.LEFT; f = z.runs[0].font; f.size = Pt(32); f.bold = True; f.name = 'Calibri'; f.color.rgb = WH
text(s, .6, 4.75, 5.4, .9, ['Banadir, Somalia', 'November 2026 SNID'], 20, WH)
s.notes_slide.notes_text_frame.text = 'This presentation summarizes the technical report on missed buildings and target areas in Banadir during the November 2026 SNID.'

# 2
s = S('Background and purpose', 'House-to-house vaccination depends on teams reaching every household in their assigned area. Tracking devices on the vaccine carriers show where teams have been while the campaign is still under way. No tracking data had been available before November. In past LQAS, a large proportion of missed children were missed because the team did not visit. This was assumed to mean that whole areas had not been visited, not that teams were nearby but missed specific houses. The 100 meter target areas were chosen on that assumption. The November tracks let us check it.', 'Introduction')
panel(s, .5, 1.45, 4.6, 5.6, 'GPS tracks in one block of Wadajir'); pic(s, 'step_tracks', .62, 2.07, 4.36, 'Satellite image of one block with GPS tracks in red'); key(s, .65, 6.6, 'GPS track', RED, True, size=16)
panel(s, 5.3, 1.45, 7.53, 3.2, 'Background')
paras(s, 5.5, 2.08, 7.15, 2.5, ['Tracking devices on the vaccine carriers show where teams have been while the campaign is still under way.', 'In past LQAS, a large proportion of missed children were missed because the team did not visit. This was assumed to mean that whole areas had not been visited.', 'The November GPS tracks make it possible to check that assumption.'], 17, 7)
panel(s, 5.3, 4.85, 7.53, 2.2, 'Purpose of the analysis')
paras(s, 5.5, 5.45, 7.15, 1.6, ['1. Describe where buildings were missed during the November 2026 SNID.', '2. Find the size and shape of target area, and the number of GPS tracks needed to count an area as visited, that best separate missed places from visited ones.'], 17, 6)

# 3
s = S('Data sources', 'The analysis covers the 20 districts of Banadir from 29 November to 5 December 2026, including mop-up. GPS tracks come from devices on the vaccine carriers, which record a location every two minutes. Building outlines were drawn from satellite imagery; they are buildings, not households. Streets come from OpenStreetMap, which lacks many lanes in the outer districts. Coordination sites come from the campaign microplanning records of 10 November.', 'Data and definitions')
for i, (f, h, b, a) in enumerate((('step_tracks', 'GPS tracks', ['708,311 GPS tracks', 'From 1,043 devices on vaccine carriers, one every two minutes'], 'GPS tracks in red'), ('step_buildings', 'Buildings', ['416,742 buildings', 'Outlines drawn from satellite imagery'], 'Building outlines in gray'), ('step_streets', 'Streets', ['OpenStreetMap', 'Lacks many lanes in the outer districts'], 'Streets in white'), ('map_ha', 'Health areas', ['175 health areas', 'In 20 districts, each with one coordination site'], 'Health area borders in yellow and district borders in white'))):
    x = .5 + i * (W + G); panel(s, x, 1.45, W, 4.95, h); pic(s, f, x + .12, 2.07, W - .24, a); text(s, x + .15, 4.95, W - .3, .4, b[0], 20, NAVY, True); text(s, x + .15, 5.4, W - .3, .95, b[1], 16)
for x, y, l, c, d in ((.5, 6.58, 'GPS track', RED, True), (3.63, 6.58, 'Building', 'D9D9D9', False), (6.75, 6.58, 'Street', 'FFFFFF', False), (9.88, 6.58, 'Health area border', 'FFE100', False), (9.88, 6.93, 'District border', 'FFFFFF', False)): key(s, x, y, l, c, d, size=16, w=2.6)

# 4
s = S('Definition of visited and missed buildings', 'All four maps show the same block in Wadajir. A building is called visited if it had a GPS track within 10 meters, or was within 10 meters of the path between two tracks that a slow-moving team left about two minutes apart, with no more than 30 meters between them. All other buildings are called missed. A missed building is one without a track nearby, not a confirmed missed household. It is best used to see how missed buildings are distributed and to compare target area designs.')
for i, (f, h, c, a) in enumerate((('step_tracks', '1. GPS tracks', 'Lines join tracks about two minutes apart, up to 30 meters', 'GPS tracks in red'), ('step_buildings', '2. Buildings', 'Building outlines from satellite imagery', 'Building outlines in gray'), ('step_near', '3. Buffer of 10 meters', 'A 10 meter buffer around the tracks and the paths between them', '10 meter buffer around the tracks'), ('step_result', '4. Classification', 'Visited if it touches the buffer, otherwise missed', 'Visited buildings in blue, missed in yellow'))):
    x = .5 + i * (W + G); panel(s, x, 1.45, W, 4.75, h); pic(s, f, x + .12, 2.07, W - .24, a); text(s, x + .15, 4.95, W - .3, 1.1, c, 17)
keys(s, 6.4, [('GPS track', RED, True, 2.1), ('10 meter buffer', 'F08A74', False, 2.6), ('Visited building', VIS, False, 2.5), ('Missed building', MISS, False, 2.5)])
text(s, .5, 6.82, 12.33, .4, 'A missed building is one without a GPS track nearby, not a confirmed missed household.', 18)

# 5
sv = [r for r in rd(G3 + 'survey_check.csv') if r['src'] == 'LQAS']; A_, B_ = [[r for r in sv if r['not_visited'] == k] for k in ('TRUE', 'FALSE')]
s = S('Comparison with LQAS surveyed households', 'The LQAS after the campaign asked why children had not been vaccinated, and one answer was that the team did not visit the house. Households that gave this answer should have a track nearby less often than others, and they did: 41% compared with 80% at 10 meters. The difference was larger at 10 meters than at any other distance tested. The definition does not work perfectly for single households. Many that reported no visit had a track nearby, which can happen when a team visits a neighbor or passes in the street. A device that records every two minutes also does not leave a track at every house. Only 14 households in the rapid coverage assessment reported no visit, so it was not used. The lines on the bars are 95% confidence intervals.')
panel(s, .5, 1.45, 7.9, 5.6, 'Households with a GPS track within each distance')
cd = CategoryChartData(); cd.categories = [r['r'] + ' meters' for r in A_]; cd.add_series('Reported the team did not visit (46)', [float(r['pct']) for r in A_]); cd.add_series('All other households (1,151)', [float(r['pct']) for r in B_])
ch = s.shapes.add_chart(XT.COLUMN_CLUSTERED, I(.65), I(2.05), I(7.6), I(4.9), cd).chart; ch.has_title = False; ch.has_legend = True; ch.legend.position = LG.BOTTOM; ch.legend.include_in_layout = False; ch.font.size = Pt(14); ch.font.name = 'Calibri'; ch.font.color.rgb = INK
v = ch.value_axis; v.visible = False; v.has_major_gridlines = False; v.minimum_scale = 0; v.maximum_scale = 104; ch.category_axis.format.line.color.rgb = EDGE
g = ch.plots[0]; g.gap_width = 45; g.overlap = -4; g.has_data_labels = True; d = g.data_labels; d.number_format = '0"%"'; d.number_format_is_linked = False; d.position = LP.INSIDE_BASE; d.font.size = Pt(16); d.font.bold = True; d.font.color.rgb = WH
NS = 'xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"'
for se, R, c in zip(g.series, (A_, B_), (H('B07A00'), BLUE)):
    se.format.fill.solid(); se.format.fill.fore_color.rgb = c
    lit = lambda k, sg: f'<c:numLit><c:formatCode>General</c:formatCode><c:ptCount val="{len(R)}"/>' + ''.join(f'<c:pt idx="{i}"><c:v>{sg * (float(r[k]) - float(r["pct"])):.2f}</c:v></c:pt>' for i, r in enumerate(R)) + '</c:numLit>'
    e = etree.fromstring(f'<c:errBars {NS}><c:errBarType val="both"/><c:errValType val="cust"/><c:noEndCap val="0"/><c:plus>{lit("hi", 1)}</c:plus><c:minus>{lit("lo", -1)}</c:minus><c:spPr><a:ln w="15875"><a:solidFill><a:srgbClr val="333333"/></a:solidFill></a:ln></c:spPr></c:errBars>')
    se._element.find(qn('c:cat')).addprevious(e)
panel(s, 8.6, 1.45, 4.23, 2.9, 'Why 10 meters was used'); paras(s, 8.8, 2.1, 3.85, 2.2, ['Households that reported no visit had a track nearby less often than others.', 'The difference was largest at 10 meters (41% compared with 80%).'], 17, 8)
panel(s, 8.6, 4.55, 4.23, 2.5, 'Buildings missed, by distance used'); table(s, 8.8, 5.2, [2.3, 1.5], [['Distance', 'Missed'], ['10 meters (used)', '42%'], ['15 meters', '30%'], ['20 meters', '23%']], .41, 16, hl=1)

# 6-8 maps
P5 = ('0–20%', '21–30%', '31–40%', '41–50%', 'Over 50%')
s = S('Missed buildings across the city', 'Each small square is 100 by 100 meters. The left map shows the number of buildings missed and the right map the percentage of buildings missed in the same square. Most missed buildings were in the built-up parts. The percentage was highest where there are few buildings, mostly toward the edges of the city.', 'Where buildings were missed')
pair(s, ('city_n', 'city_p'), ('Number missed, by 100 meter square', 'Percentage missed, by 100 meter square'), (('1–4', '5–9', '10–19', '20–39', '40+'), ('0–20%', '21–40%', '41–60%', '61–80%', '81–100%')), ('Number of missed buildings by 100 meter square', 'Percentage of buildings missed by 100 meter square'), '175,212 of 416,742 buildings (42%) were missed, mostly in the built-up parts of the city.')
s = S('Missed buildings by district', 'Six large districts, Garasbaley, Danyile, Darusalam, Dharkenly, Kahda and Heliwa, held 71% of all missed buildings. The percentage missed ranged from 10% in Hamar Weyn and Shibis to 60% in Darusalam. The maps exclude 3,054 buildings outside the November target areas, of which 2,660 were missed.')
pair(s, ('ar_d_m', 'ar_d_p'), ('Number missed, by district', 'Percentage missed, by district'), (('≤1,000', '1,001–5,000', '5,001–10,000', '10,001–20,000', 'Over 20,000'), P5), ('Number of missed buildings by district', 'Percentage of buildings missed by district'), 'Garasbaley, Danyile, Darusalam, Dharkenly, Kahda and Heliwa held 71% of all missed buildings. The percentage missed ranged from 10% to 60%.')
s = S('Missed buildings by health area', 'The percentage missed varied more between health areas than between districts. More than half of the buildings were missed in 39 of the 175 health areas, and no more than 20% in 30 of them. Half of the missed buildings were in 33 health areas. The maps exclude 3,054 buildings outside the November target areas.')
pair(s, ('ar_H_m', 'ar_H_p'), ('Number missed, by health area', 'Percentage missed, by health area'), (('≤250', '251–500', '501–1,000', '1,001–2,000', 'Over 2,000'), P5), ('Number of missed buildings by health area', 'Percentage of buildings missed by health area'), 'More than half of the buildings were missed in 39 of the 175 health areas. Half of the missed buildings were in 33 health areas.')

# 9
dn = rd(G2 + 's2_density.csv'); ct = [r['band'] for r in dn]
s = S('Building density', 'The percentage missed was highest where there were few buildings: 82% in 100 meter squares with one to four buildings, compared with 35% in squares with 30 to 49. It rose slightly again, to about 40%, in the most crowded squares. Sparsely built places account for few of the missed buildings, however. Squares with 20 or more buildings held 71% of them.')
for x, h, k, c, t in ((.5, 'Percentage of buildings missed', 'pct', GOLD, 94), (6.79, 'Share of all missed buildings', 'share', GRAY, 36)): panel(s, x, 1.45, 6.04, 4.75, h); bars(s, x + .1, 2.0, 5.84, 4.15, ct, [float(r[k]) for r in dn], [c] * 7, 'Buildings in the 100 meter square', t)
text(s, .5, 6.4, 12.33, .8, 'The percentage missed was highest in sparsely built places, but squares with 20 or more buildings held 71% of missed buildings.', 18)

# 10
cs = [r for r in rd(G2 + 's2_coord_sites.csv') if r['hf'] == 'NA' and r['band'] != 'All']; assert len(cs) == 6
s = S('Distance from the coordination site', 'The coordination site is where teams start and report each day. Distance was measured in a straight line from each building to the site of its own health area. The percentage of buildings missed rose steadily with distance, from 27% within 250 meters to 67% beyond 1,500 meters. Buildings more than 1,000 meters away made up 21% of all buildings but 28% of missed buildings. Of the 175 sites, 45% were health facilities.')
panel(s, .5, 1.45, 8.2, 5.6, 'Percentage of buildings missed'); bars(s, .65, 2.05, 7.9, 4.9, ['Under 250', '250–500', '500–750', '750–1,000', '1,000–1,500', 'Over 1,500'], [float(r['pct']) for r in cs], [GOLD] * 6, 'Distance from the coordination site of the health area (meters)', 78)
panel(s, 8.9, 1.45, 3.93, 5.6, 'Result'); paras(s, 9.1, 2.15, 3.55, 4.8, ['Each health area has one coordination site, where teams start and report each day.', 'The percentage missed rose steadily with distance from the site.', 'Buildings more than 1,000 meters away made up 21% of all buildings but 28% of missed buildings.'], 18, 12)

# 11
s = S('Borders between districts and health areas', 'The question was whether buildings are missed near borders, where each team may think the other is covering. Of the buildings within 50 meters of another district, 51% were missed, compared with 41% of buildings farther away. The percentage was higher near the border in 19 of the 20 districts, and density and distance from the coordination site did not explain the difference. These buildings make up 5% of all missed buildings. Borders between health areas in the same district did not show this problem. Teams from both sides may pass close to these borders.')
panel(s, .5, 1.45, 7.4, 5.6, 'Percentage of buildings missed'); bars(s, .65, 2.05, 7.1, 4.9, ['Within 50 meters of\nanother district', 'Within 50 meters of another\nhealth area, same district', 'Elsewhere'], (100 * 9084 / 17890, 100 * 22301 / 59690, 100 * 141167 / 336108), [GOLD, GRAY, GRAY], None, 60)
panel(s, 8.1, 1.45, 4.73, 2.7, 'Borders between districts'); paras(s, 8.3, 2.1, 4.35, 2.0, ['Higher near the border in 19 of the 20 districts. Density and distance from the coordination site did not explain it.', '5% of all missed buildings.'], 17, 8)
panel(s, 8.1, 4.35, 4.73, 2.7, 'Borders between health areas'); paras(s, 8.3, 5.0, 4.35, 2.0, ['No such problem within the same district. Teams from both sides may pass close to these borders.', '13% of all missed buildings.'], 17, 8)

# 12
s = S('Clusters of missed buildings', 'Missed buildings within 10 meters of each other were grouped into clusters. Only 10% of missed buildings stood alone, and just over half were in clusters of two to 20. Clusters of six to 20 buildings were typically about 55 meters wide. These small clusters are gaps inside areas where teams were working, and a 100 meter target area easily hides them. Half of all missed buildings were within 21 meters of a visited building. At the other end, 26% were in 308 clusters of more than 50 buildings, where whole streets or neighborhoods were missed.')
LT, DK = H('F0C35A'), H('8A5A00')
panel(s, .5, 1.45, 7.9, 4.95, 'Share of all missed buildings, by size of cluster'); bars(s, .65, 2.0, 7.6, 4.35, ['Alone', '2–5\n(16 m)', '6–20\n(55 m)', '21–50\n(135 m)', '51–200\n(250 m)', 'Over 200\n(520 m)'], (10.4, 27.1, 25.3, 11.2, 13.2, 12.8), [LT, GOLD, GOLD, GRAY, DK, DK], 'Missed buildings in the cluster (typical width)', 32)
for y, c, h, n, b in ((1.45, LT, 'Alone', '10%', 'no other missed building within 10 meters'), (3.1, GOLD, 'Clusters of 2 to 20', '52%', 'gaps inside areas where teams were working'), (4.75, DK, 'Clusters of more than 50', '26%', 'whole streets or neighborhoods missed')):
    panel(s, 8.6, y, 4.23, 1.65 if y > 4 else 1.5, h); box(s, 8.8, y + .75, .22, .5, c); text(s, 9.15, y + .55, 1.2, .9, n, 32, NAVY, True, an=AN.MIDDLE); text(s, 10.35, y + .55, 2.35, .9, b, 16, an=AN.MIDDLE)
text(s, .5, 6.6, 12.33, .6, 'Half of all missed buildings were within 21 meters of a visited building.', 18)

# 13
s = S('Location relative to streets: method', 'All three maps show the same 300 meter neighborhood of Danyile. A street section between two junctions was called traveled if at least half of its length was within 10 meters of a track. Each missed building was then matched to its nearest mapped street. In the third map, yellow buildings are on untraveled streets in a larger missed zone, and orange ones are on an untraveled street between streets that were traveled. Gray buildings were missed on a traveled street or had no mapped street nearby.')
for i, (f, h, c, a) in enumerate((('mt_tracks', '1. GPS tracks', 'One 300 meter neighborhood of Danyile', 'GPS tracks in red'), ('mt_streets', '2. Streets classified', 'Traveled if at least half of the section between two junctions was within 10 meters of a track', 'Traveled streets in green and untraveled in magenta, with GPS tracks on top'), ('mt_buildings', '3. Buildings classified', 'Each missed building was matched to its nearest mapped street', 'Visited and missed buildings by street category'))):
    x = .5 + i * (W3 + G3x); panel(s, x, 1.45, W3, 4.85, h); pic(s, f, x + .32, 2.02, 3.34, a); text(s, x + .15, 5.42, W3 - .3, .85, c, 16)
for x, y, l, c, d in ((.5, 6.45, 'GPS track', RED, True), (2.1, 6.45, 'Street traveled', '2BFF3A', False), (2.1, 6.83, 'Street not traveled', 'FF2BF0', False), (4.45, 6.45, 'Visited building', VIS, False), (4.45, 6.83, 'Missed: street traveled, or no street', H('B9B9B9'), False), (8.3, 6.45, 'Missed: street not traveled, larger missed zone', MISS, False), (8.3, 6.83, 'Missed: not traveled, between traveled streets', H('FF9500'), False)): key(s, x, y, l, c, d, size=16, w=4.7)

# 14
s = S('Location relative to streets: results', 'Over half of missed buildings were on streets that no team had traveled: 41% in a larger missed zone and 14% on a street between streets that were traveled. Another 27% were on streets that a team had traveled, either facing the street or behind other buildings. A building was counted as behind others if another building stood between it and the street. The other 18% had no mapped street within 40 meters. About half of those are within 50 meters of a visited building, so this group is mixed.')
MG, GN = H('C218B8'), H('1E9E3A'); n = (72307, 23747, 27350, 19768, 32040); assert sum(n) == 175212
panel(s, .5, 1.45, 7.3, 4.95, 'Share of all missed buildings')
hbar(s, .6, 2.0, 7.1, 4.35, ['Street not traveled, in a larger missed zone', 'Street not traveled, between traveled streets', 'Street traveled, building faces the street', 'Street traveled, building is behind others', 'No mapped street within 40 meters'], [100 * k / 175212 for k in n], [MG, MG, GN, GN, GRAY], 50, size=15, lab=18)
panel(s, 8.0, 1.45, 4.83, 4.95, 'What it suggests')
for i, tx in enumerate(('May be missing from the microplan or route, or the team missed a whole section', 'The team was nearby but left out a street', 'The team passed without stopping, or kept to one side of the street', 'The team did not look for houses behind the first row', 'Mixed: about half are within 50 meters of a visited building')): text(s, 8.2, 2.07 + i * .845, 4.5, .8, tx, 16, an=AN.MIDDLE)
keys(s, 6.65, [('Street not traveled (55%)', MG, False, 3.4), ('Street traveled (27%)', GN, False, 3.1), ('No mapped street (18%)', GRAY, False, 3)])

# 15
s = S('Location relative to streets: examples', 'These are three examples of missed buildings that were not on an untraveled street. The top row shows streets and GPS tracks, and the bottom row shows buildings in the same place. In Heliwa, teams traveled the streets but some buildings facing them were missed. In Yaqshid, the missed buildings in orange are behind others. In Garasbaley, there is no mapped street within 40 meters of the buildings in white.')
for i, (f, h) in enumerate((('face', 'Heliwa: facing a traveled street'), ('behind', 'Yaqshid: behind other buildings'), ('none', 'Garasbaley: no mapped street'))):
    x = .5 + i * (W3 + G3x); panel(s, x, 1.35, W3, 5.15, h); w = 3.5; hh = w * 114 / 180; pic(s, f'loc_{f}_1', x + (W3 - w) / 2, 1.93, w, h + ', streets and GPS tracks'); pic(s, f'loc_{f}_2', x + (W3 - w) / 2, 1.98 + hh, w, h + ', visited and missed buildings')
for x, y, l, c, d in ((.5, 6.62, 'GPS track', RED, True), (.5, 6.97, 'Street traveled', '2BFF3A', False), (2.7, 6.62, 'Visited building', VIS, False), (2.7, 6.97, 'Missed: street not traveled', '6B3FE0', False), (6.0, 6.62, 'Missed: faces a traveled street', MISS, False), (6.0, 6.97, 'Missed: behind others on a traveled street', 'FF7A00', False), (10.3, 6.62, 'Missed: no mapped street', 'FFFFFF', False)): key(s, x, y, l, c, d, size=15, w=4)

# 16
s = S('What this means for teams', 'The 41% of missed buildings in larger missed zones point to possible problems in microplanning or in planning the route of each team. Another 40% were on streets a team had traveled, or on an untraveled street between traveled ones. Here the team was in the right place but missed some of the buildings, and more time for vaccination and better training and supervision are the likely remedies. Supervisors of neighboring districts can agree before the campaign which team covers each side of the district border. Health areas with many buildings far from the coordination site may need closer supervision there, or transport for the teams.')
HW = 6.07
for i, (h, n, b) in enumerate((('Larger missed zones', '41%', ['of all missed buildings', 'Possible problems in microplanning, or in planning the route of each team.']), ('Missed buildings close to where a team worked', '40%', ['of all missed buildings', 'More time for vaccination, and better training and supervision: cover every street, work both sides, and ask at each house about homes behind it.']), ('District borders', '51%', ['of buildings within 50 meters of another district were missed', 'Supervisors can agree before the campaign which team covers each side of the border.']), ('Far from the coordination site', '67%', ['of buildings beyond 1,500 meters were missed', 'Closer supervision there, or transport for the teams.']))):
    x = .5 + (i % 2) * (HW + .19); y = 1.45 + (i // 2) * 2.85; panel(s, x, y, HW, 2.65, h); text(s, x + .2, y + .6, 1.45, 1.95, n, 40, NAVY, True, an=AN.MIDDLE); text(s, x + 1.75, y + .6, HW - 1.95, 1.95, b, 17, an=AN.MIDDLE, gap=6)

# 17
s = S('From missed buildings to target areas', 'So far we have looked at single buildings, after the campaign. During a campaign, each place has to be classified as visited or not visited so that teams can be sent back. The ideal would be to classify each house, but the device shows where the team was, not which doors were knocked on, and it records only every two minutes. Satellite imagery identifies buildings, not houses, and there are more than 400,000 of them. So the map is divided into target areas, each classified as a whole. Both maps show the same 300 meter neighborhood of Darusalam.', 'Choosing target areas')
for x, f, h, a in ((.5, 'tr_buildings', 'Buildings', 'Visited and missed buildings'), (4.675, 'tr_nov', 'November target areas, same place', 'The same place with November target areas')): panel(s, x, 1.45, W3, 4.45, h); pic(s, f, x + .12, 2.05, W3 - .24, a)
panel(s, 8.85, 1.45, 3.98, 5.6, 'Why target areas are used'); paras(s, 9.03, 2.1, 3.65, 4.9, ['During the campaign, each place has to be classified as visited or not visited, so that teams can be sent back.', 'Single houses cannot be classified. The device shows where the team was, not which doors were knocked on.', 'There are more than 400,000 buildings, too many to follow up one by one.', 'Target areas are small pieces of the map that are each classified as a whole.'], 17, 9)
for x, y, l, c in ((.5, 6.1, 'Visited building', VIS), (.5, 6.47, 'Missed building', MISS), (4.675, 6.1, 'Target area classified as visited', TV), (4.675, 6.47, 'Target area classified as not visited', TN)): key(s, x, y, l, c, size=16, w=3.6)

# 18
s = S('The 100 meter target areas used in November', 'If a team works in only part of a large target area, the whole area is counted as visited and the buildings missed elsewhere in it disappear from view. All three of these target areas were classified as visited because they held at least two GPS tracks. The Wadajir example is close to the median. In November, 93% of the target areas classified as visited contained at least one missed building, and only 18% of missed buildings were in an area classified as not visited.')
for i, (f, h, n, b) in enumerate((('ex_BAN-HWD-0115', 'Hawal Wadag', '18 of 29 missed', '8 GPS tracks'), ('ex_BAN-MDN-0538', 'Wadajir', '9 of 26 missed', '30 GPS tracks'), ('ex_BAN-WDA-0101', 'Warta Nabada', '3 of 34 missed', '54 GPS tracks'))):
    x = .5 + i * (W3 + G3x); panel(s, x, 1.4, W3, 4.45, h + ': classified as visited'); w = 3.25; pic(s, f, x + (W3 - w) / 2, 1.98, w, f'100 meter target area in {h} with visited and missed buildings and tracks'); text(s, x + .2, 5.28, 2.2, .5, n, 19, NAVY, True, an=AN.MIDDLE); text(s, x + 2.3, 5.28, W3 - 2.5, .5, b, 16, al=AL.RIGHT, an=AN.MIDDLE)
keys(s, 6.0, [('GPS track', RED, True, 2.1), ('Visited building', VIS, False, 2.5), ('Missed building', MISS, False, 2.5), ('Target area border', 'border', False, 3)])
text(s, .5, 6.42, 12.33, .8, '93% of target areas classified as visited contained at least one missed building. Only 18% of missed buildings were in a target area classified as not visited.', 18)

# 19
s = S('Target area designs compared', 'The 100 meter grid used in November, which had 50 meter squares in some dense areas, was compared with 14 new sets of target areas covering all of Banadir: squares of 30, 40, 60, 80 and 100 meters, aligned to the streets or laid north to south, and groups of about 5, 12, 20 or 35 neighboring buildings. Every building belongs to one target area, and areas stay within health area boundaries. These are three of the designs, in one neighborhood of Darusalam. The bottom row shows how each area would be classified with a minimum of two GPS tracks.')
for i, (f, h) in enumerate((('nov', 'November 100 meter grid'), ('s40', 'Street-aligned squares, 40 m'), ('g12', 'Groups of about 12 buildings'))):
    x = .5 + i * (W3 + G3x); panel(s, x, 1.35, W3, 5.05, h); w = 3.36; hh = w * 190 / 300; pic(s, f'ds_{f}_1', x + (W3 - w) / 2, 1.9, w, h + ', buildings'); pic(s, f'ds_{f}_2', x + (W3 - w) / 2, 1.95 + hh, w, h + ', classification')
keys(s, 6.5, [('Visited building', VIS, False, 2.2), ('Missed building', MISS, False, 2.2), ('Area classified as visited', TV, False, 2.9), ('Area classified as not visited', TN, False, 3.2), ('Border', 'border', False, 1.2)])
text(s, .5, 6.88, 12.33, .4, 'Also compared: squares of 30, 60, 80 and 100 meters, north–south squares, and groups of 5, 20 and 35 buildings.', 17)

# 20
s = S('Minimum number of GPS tracks', 'An area counts as visited when it holds a minimum number of GPS tracks. In November the minimum was two. With one track every two minutes, this represents about four minutes, the estimated time needed at one house to knock, explain, give the drops, and mark the finger and the door. If the devices were set to record every minute, four tracks would represent the same four minutes. The minimum can also depend on the number of buildings, since an area with many houses takes longer to cover. It then rises with the square root of the number of buildings, so four times as many buildings need about twice as many tracks.')
panel(s, .5, 1.45, 6.04, 5.6, 'Same minimum for every area')
paras(s, .7, 2.15, 5.64, 2.4, ['An area counts as visited when it holds a minimum number of GPS tracks. Values from one to five were compared.', 'Two GPS tracks represent about four minutes, the estimated time needed at one house.'], 18, 10)
table(s, .7, 4.5, [4.1, 1.5], [['GPS tracks that represent four minutes', 'Minimum'], ['One track every two minutes (November)', '2'], ['One track every minute', '4']], .48, 16)
panel(s, 6.79, 1.45, 6.04, 5.6, 'Scaled to the number of buildings')
paras(s, 6.99, 2.15, 5.64, 2.4, ['An area with many houses takes longer to cover.', 'The minimum rises with the square root of the number of buildings: four times as many buildings need about twice as many GPS tracks.'], 18, 10)
table(s, 6.99, 4.5, [4.1, 1.5], [['Example', 'Minimum'], ['40 meter square with 4 buildings', '2'], ['40 meter square with 10 buildings', '3'], ['November area with 24 buildings', '20']], .48, 16)

# 21
s = S('How the designs were compared', 'Both maps show the same neighborhood of Darusalam with 40 meter squares, and purple marks the target areas classified as not visited. On the left are the missed buildings. They should be inside purple areas, because those are the places a team would be sent back to. On the right are the visited buildings. Those inside purple areas mean repeat visits to places already covered. Each combination of design and minimum was judged on these two percentages for the whole of Banadir.')
for x, f, h, bs in ((.5, 'pc_missed', 'Missed buildings in not-visited areas', ['This percentage should be high.', 'A team would be sent back to these buildings.']), (6.79, 'pc_visited', 'Visited buildings in not-visited areas', ['This percentage should be low.', 'It represents repeat visits to places already covered.'])): panel(s, x, 1.45, 6.04, 4.85, h); pic(s, f, x + .12, 2.07, 4.1, h); paras(s, x + 4.35, 2.2, 1.6, 3.9, bs, 17, 12)
keys(s, 6.5, [('Missed building', MISS, False, 2.6), ('Visited building', VIS, False, 2.6), ('Target area classified as not visited', TN, False, 4)])

# 22
gm = [r for r in rd(G3 + 'grade_main.csv') if r['labels'] == '10 m']; gg = {(r['version'], r['rule']): (100 * float(r['Se']), 100 * (1 - float(r['Sp']))) for r in gm}; R2 = '>=2 points (November rule)'
s = S('Results by size and shape of target area', 'With a minimum of two GPS tracks, 18% of missed buildings were in areas classified as not visited with the November grid, 41% with 60 meter squares and 64% with 40 meter squares. At 30 meters this rose to 80%, but so did the percentage of visited buildings in those areas, to 27%. Shape made little difference: street-aligned squares, north to south squares and groups of buildings of similar size gave similar results.')
# one block per shape; both measures share the same rows and the same scale
GP = [('November grid', [('November target areas', '100 m')]), ('Street-aligned squares', [(f'Street-aligned grid {k} m', f'{k} m') for k in (30, 40, 60, 80, 100)]), ('North–south squares', [(f'North-south grid {k} m', f'{k} m') for k in (30, 40, 60, 80, 100)]), ('Groups of buildings (approximate number)', [(f'Building clusters ~{k} bld', f'{k}') for k in (5, 12, 20, 35)])]
assert sum(len(r) for _, r in GP) == 15
for x, w, h in ((.5, 2.3, 'Shape'), (2.8, 5.75, 'Missed buildings in not-visited areas (higher is better)'), (8.55, 4.28, 'Visited buildings (lower is better)')):
    b = box(s, x, 1.4, w, .45, NAVY, line=NAVY, lw=1.5); f = b.text_frame; f.vertical_anchor = AN.MIDDLE; f.margin_left = I(.12); f.margin_top = f.margin_bottom = 0; f.word_wrap = False; runs(f, h, 17, WH, True, AL.LEFT)
U = .268; y = 1.93
for nm, R in GP:
    hh = U * len(R) + .1; box(s, .5, y, 12.33, hh, WH, line=NAVY, lw=1.25); b = box(s, .5, y, 2.3, hh, PALE, line=NAVY, lw=1.25); f = b.text_frame; f.vertical_anchor = AN.MIDDLE; f.margin_left = I(.12); f.margin_top = f.margin_bottom = 0; f.word_wrap = True; runs(f, nm, 17, NAVY, True, AL.LEFT)
    box(s, 8.55, y, 4.28, hh, line=NAVY, lw=1.25)
    for k, (cx, cw, x0, mx) in enumerate(((2.85, 5.6, .16, 92), (8.6, 4.2, .02, 92 * (4.2 * .98) / (5.6 * .84)))):
        v = [gg[a, R2][k] for a, _ in R]; n0 = len(s.shapes)
        H2 = U * len(R) + .2; hbar(s, cx, y - .05, cw, H2, [l for _, l in R], [z if z < .5 else round(z) for z in v], [(GOLD, BLUE)[k]] * len(R), mx, '[<0.5]"<1%";0"%"', size=14, gap=28)
        ch = s.shapes[n0].chart; a = ch.category_axis
        if k: a.tick_label_position = TL.NONE
        a.major_tick_mark = TM.NONE
        pa = ch._chartSpace.chart.plotArea; o = pa.find(qn('c:layout'))
        if o is not None: pa.remove(o)
        pa.insert(0, etree.fromstring(f'<c:layout {NS}><c:manualLayout><c:layoutTarget val="inner"/><c:xMode val="edge"/><c:yMode val="edge"/><c:x val="{x0}"/><c:y val="{.1 / H2}"/><c:w val="{1 - x0}"/><c:h val="{1 - .2 / H2}"/></c:manualLayout></c:layout>'))
    y += hh + .07
text(s, .5, 6.65, 12.33, .7, 'Smaller areas separated missed and visited buildings much better. Shape made little difference. All designs here use a minimum of two GPS tracks.', 18)

# 23
RU = [('>=1 point', '1'), (R2, '2'), ('>=3 points', '3'), ('>=4 points', '4'), ('>=5 points', '5'), ('scaled (adequacy 60%)', 'Scaled')]; VS = [('November target areas', 'November')] + [(f'Street-aligned grid {k} m', f'{k} m') for k in (100, 80, 60, 40, 30)]
s = S('Results by minimum number of GPS tracks', 'For large areas, changing the minimum from one to five made little difference, because a team working anywhere inside them leaves many tracks. Scaling helped large areas considerably, raising the November grid from 18% to 61%, but 21% of visited buildings were then also in areas classified as not visited. For 40 meter squares, two tracks, three tracks and scaling were about equally good overall: each gain in missed buildings was matched by a similar rise in visited buildings.')
for x, k, h, hi in ((.5, 0, 'Missed buildings in not-visited areas (higher is better)', '8A5A00'), (6.79, 1, 'Visited buildings in not-visited areas (lower is better)', '12477A')):
    panel(s, x, 1.45, 6.04, 4.65, h); mx = max(gg[v, r][k] for v, _ in VS for r, _ in RU); rows = [['Size'] + [b for a, b in RU]]; fl = {}; hc = H(hi)
    for i, (v, l) in enumerate(VS, 1):
        row = [l]
        for j, (r, _) in enumerate(RU, 1): z = gg[v, r][k]; row.append('<1%' if z < .5 else f'{z:.0f}%'); fl[i, j] = C(*[int(247 + (hc[m] - 247) * z / mx) for m in range(3)])
        rows.append(row)
    text(s, x + 1.45, 2.05, 4.44, .3, 'Minimum number of GPS tracks', 15, GR, al=AL.CENTER); table(s, x + .15, 2.4, [1.3] + [.74] * 6, rows, .5, 15, fills=fl); box(s, x + 2.19, 4.9, .74, .5, line=RED, lw=3)
key(s, .5, 6.25, 'Recommended: 40 meter squares with a minimum of two GPS tracks', WH, size=16, w=8); box(s, .5, 6.28, .2, .2, line=RED, lw=2.5)
text(s, .5, 6.62, 12.33, .7, 'For large areas, the minimum made little difference unless it was scaled. For 40 meter squares, two GPS tracks, three GPS tracks and scaling were about equally good overall.', 17)

# 24
s = S('Leading combinations compared with the November grid', 'The recommended combination places 64% of missed buildings in areas that would be followed up, compared with 18% with the November grid, while 12% of visited buildings would also be in such areas. A minimum of three, or 30 meter squares, would capture more missed buildings but add about 6,500 and 17,000 areas to follow up. Geographic coverage is the percentage of target areas classified as visited. Population coverage is the percentage of the estimated population under five living in those areas. All campaign and mop-up days are taken together.')
panel(s, .5, 1.45, 12.33, 4.1, 'Target areas and minimum number of GPS tracks')
table(s, .65, 2.15, [3.63, 1.75, 1.75, 1.75, 1.55, 1.6], [['Design and minimum', 'Missed buildings in not-visited areas', 'Visited buildings in not-visited areas', 'Number of not-visited areas', 'Geographic coverage', 'Population coverage'], ['November 100 m grid, 2 (as used)', '18%', '<1%', '2,770', '81%', '94%'], ['November 100 m grid, scaled', '61%', '21%', '6,791', '54%', '72%'], ['40 m squares, 2 (recommended)', '64%', '12%', '31,237', '61%', '71%'], ['40 m squares, 3', '72%', '20%', '37,765', '53%', '64%'], ['30 m squares, 1', '69%', '14%', '48,395', '62%', '68%']], .53, 17, hl=3, hsize=14)
text(s, .5, 5.8, 12.33, 1.2, 'Street-aligned squares of 40 meters with a minimum of two GPS tracks place far more missed buildings in areas that would be followed up than the November grid does, while keeping repeat visits limited.', 18)

# 25
s = S('November grid compared with 40 meter squares', 'This shows the recommended design against the November grid, for the same campaign and with a minimum of two GPS tracks in both. Each bar is all the buildings in that kind of area, and the percentages in a bar add to 100%. In the November areas classified as visited, 37% of buildings had been missed, about 141,000. With 40 meter squares this falls to 23%, about 63,000. In areas classified as not visited, 98% of buildings had been missed with the November grid, but these areas held few buildings. With 40 meter squares, 21% of the buildings in areas classified as not visited had in fact been visited. The November totals are lower because 3,054 buildings were outside the target areas.')
for x0, h, v in ((.5, 'November 100 meter grid', ((240486, 140747), (650, 31805))), (6.79, 'Street-aligned squares, 40 meters', ((212095, 62680), (29434, 112530)))):
    panel(s, x0, 1.45, 6.04, 4.6, h); x1 = x0 + .25; Wb = 5.54
    for r, (row, lb) in enumerate(zip(v, ('visited', 'not visited'))):
        y = 2.12 + r * 1.95; N = sum(row); text(s, x1, y, Wb, .35, f'{N:,} buildings in areas classified as {lb}', 17, INK, True); x = x1
        for c, n in enumerate(row):
            w = Wb * n / N; b = box(s, x, y + .42, w, .85, (VIS, MISS)[c]); pc = f'{100 * n / N:.0f}%'; wd = ('visited', 'missed')[c]
            if w > .9:
                f = b.text_frame; f.vertical_anchor = AN.MIDDLE; f.word_wrap = False; f.margin_left = f.margin_right = f.margin_top = f.margin_bottom = 0
                for k, (tx, sz) in enumerate(((pc, 28), (wd, 16))): q = f.paragraphs[0] if k == 0 else f.add_paragraph(); q.alignment = AL.CENTER; q.line_spacing = .85; u = q.add_run(); u.text = tx; u.font.size = Pt(sz); u.font.bold = sz == 28; u.font.name = 'Calibri'; u.font.color.rgb = H('1A1A1A')
            lab = f'{n:,} buildings' if w > .9 else f'{pc} visited ({n:,} buildings)'
            text(s, x1 if c == 0 else x1 + Wb - 2.5, y + 1.32, 3.2 if c == 0 else 2.5, .3, lab, 14, GR, al=AL.LEFT if c == 0 else AL.RIGHT)
            if r == 0 and c == 1: box(s, x, y + .42, w, .85, line=RED, lw=3.5)
            x += w
text(s, .5, 6.25, 12.33, .8, 'Missed buildings in areas classified as visited (outlined in red) would not be followed up. They fall from 140,747 to 62,680.', 18)

# 26
s = S('Recommended target area design', 'The recommendation is street-aligned squares of 40 meters with a minimum of two GPS tracks. Aligning the squares to the streets is a practical choice, because it keeps both sides of a main street together. Supervisors will have more areas to follow up. Reported coverage will be lower even if teams do the same work: November population coverage would have been 71% instead of 94%, and geographic coverage 61% instead of 81%. Visited buildings held an estimated 65% of the population under five, so 71% is much closer to this than 94%. The population estimates assume that the population of each November target area was shared equally among its buildings.')
panel(s, .5, 1.45, W3, 5.6, 'Recommended design'); pic(s, 'grid40', .62, 2.07, W3 - .24, '40 meter target areas in Darusalam, green if visited and purple if not', 2.5); key(s, .65, 4.66, 'Visited', TV, w=1.3, size=16); key(s, 2.0, 4.66, 'Not visited', TN, w=1.7, size=16)
paras(s, .65, 5.08, W3 - .3, 1.95, ['Squares of 40 meters, aligned to the streets', 'Minimum of two GPS tracks', 'Keeps both sides of a main street together'], 17, 4)
x = .5 + W3 + G3x; panel(s, x, 1.45, 8.155, 2.85, 'November results with each design'); table(s, x + .2, 2.1, [3.35, 2.2, 2.2], [['', 'November grid', '40 m squares'], ['Geographic coverage', '81%', '61%'], ['Population coverage', '94%', '71%'], ['Areas classified as not visited', '2,770', '31,237']], .5, 18)
panel(s, x, 4.5, 8.155, 2.55, 'Interpreting coverage'); paras(s, x + .2, 5.12, 7.75, 1.9, ['Reported coverage will be lower even if teams do the same work, so results should not be compared directly with those reported for November.', 'Visited buildings held an estimated 65% of the population under five. The 71% with 40 meter squares is much closer to this than the 94% with the November grid.'], 17, 7)

# 27
s = S('Checks and limitations', 'The same conclusion held when buildings were counted as visited at 15 or 20 meters, and when GPS error was added to the tracks. Two tracks was the best minimum, or very close to it, in districts holding 90% of buildings. In seven mostly central districts, three to five would have worked better. On the limitations: the same tracks were used to decide which buildings were visited and to classify the target areas, which probably favors small areas to some degree. Many households live in a compound with several small buildings. All days were analyzed together, so the performance of the new areas day by day is not known. The four minutes for a house visit is an estimate and was not measured.', 'Limitations and conclusion')
panel(s, .5, 1.45, 6.04, 5.6, 'Checks on the recommendation'); paras(s, .7, 2.15, 5.64, 4.8, ['The same conclusion held when buildings were counted as visited at 15 or 20 meters, and when GPS error was added to the tracks.', 'GPS accuracy was 3 meters or better for 96% of GPS tracks, so it does not set a lower limit on size.', 'Two GPS tracks was the best minimum, or very close to it, in districts holding 90% of buildings. In seven mostly central districts, three to five would have worked better.'], 18, 14)
panel(s, 6.79, 1.45, 6.04, 5.6, 'Limitations'); paras(s, 6.99, 2.1, 5.64, 4.9, ['The results describe agreement with GPS tracks, not vaccination.', 'The same GPS tracks were used to define visited buildings and to classify target areas, which probably favors small areas to some degree.', 'Not all buildings are houses, and the building file leaves out some structures.', 'OpenStreetMap lacks many lanes in the outer districts.', 'All days were analyzed together, so day-by-day performance is not known.', 'The results come from one campaign and should be checked before being used outside Banadir.'], 17, 7)

# 28
s = S('Conclusion', 'Many buildings were missed in November, mostly in small gaps close to where teams were working, and the 100 meter grid showed few of them. Target areas of 40 meters with a minimum of two GPS tracks would show about two thirds of missed buildings instead of fewer than one in five. Larger missed zones call for better microplanning, and the smaller gaps for training and supervision of teams.')
for i, (h, b) in enumerate((('Where buildings were missed', ['42% of buildings had no GPS track within 10 meters.', 'Most were in small gaps close to where teams were working.', 'They were more common far from coordination sites and along district borders.']), ('Target areas', ['The 100 meter grid showed fewer than one in five missed buildings.', 'Target areas of 40 meters, with a minimum of two GPS tracks, are recommended for the next campaign.', 'They would show about two thirds of missed buildings.']), ('Teams and supervision', ['Larger missed zones call for better microplanning.', 'Smaller gaps call for training and supervision of teams.', 'Supervisors will have more areas to follow up, and reported coverage will be lower for the same work.']))):
    x = .5 + i * (W3 + G3x); panel(s, x, 1.45, W3, 5.0, h); paras(s, x + .2, 2.2, W3 - .4, 4.2, b, 19, 16)
p.save(sys.argv[1] if len(sys.argv) > 1 else D + 'missed_buildings_deck_rebuild.pptx')
