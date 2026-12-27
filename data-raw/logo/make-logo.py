# Draws the packsmith logo as an SVG with the lettering turned into outlines.
import sys, math
from fontTools.ttLib import TTFont
from fontTools.varLib.instancer import instantiateVariableFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
font_file, out, variant = sys.argv[1:4]
font = instantiateVariableFont(TTFont(font_file), {"wght": 700})
glyphs, cmap, upm = font.getGlyphSet(), font.getBestCmap(), font["head"].unitsPerEm
def word(text, cx, baseline, size, track=0):
    k = size/upm; adv = [glyphs[cmap[ord(c)]].width*k + track for c in text]
    x = cx - (sum(adv)-track)/2; d = []
    for c, a in zip(text, adv):
        pen = SVGPathPen(glyphs, lambda v: f"{v:.1f}")
        glyphs[cmap[ord(c)]].draw(TransformPen(pen, (k,0,0,-k,x,baseline))); d.append(pen.getCommands()); x += a
    return " ".join(d)
STRAW, BRONZE, LEATHER, PURPLE = "#F4C652", "#D27A2C", "#8C4A1F", "#7A3B74"
BLUE, DEEP, STEEL, SHADE = "#23508A", "#143259", "#E6EDF3", "#B9C6D3"
SKIN, BLUSH, WOOD = "#E3A77C", "#C98658", "#7B4A22"
W, H = 519.6, 600
def hexagon(inset):
    r = 300 - inset; return " ".join(f"{W/2+r*math.sin(math.radians(a)):.1f},{300-r*math.cos(math.radians(a)):.1f}" for a in range(0,360,60))
c = W/2
def line(points, colour, width, extra=""):
    d = "M" + " L".join(f"{x:.1f},{y:.1f}" for x, y in points)
    return f'<path d="{d}" fill="none" stroke="{colour}" stroke-width="{width}" stroke-linecap="round" stroke-linejoin="round" {extra}/>'
def shape(d, colour, extra=""): return f'<path d="{d}" fill="{colour}" {extra}/>'
# variant "full" has the name, "icon" does not
icon = variant in ("icon", "tab")
bench = 402
l, r, t = c-70, c+70, 318            # front of the package
f = lambda x: 1/(1+math.exp(-9*(x-.5)))
curve = [(l+20+(r-l-42)*i/48, bench-17-(bench-t-36)*(f(i/48)-f(0))/(f(1)-f(0))) for i in range(49)]
tip = curve[-1]
out_parts = []
add = out_parts.append
# body: shirt, neck, apron
add(shape(f"M{c-92},{bench} L{c-92},268 C{c-92},226 {c-60},214 {c-30},208 L{c+30},208 C{c+60},214 {c+92},226 {c+92},268 L{c+92},{bench} Z", STEEL))
add(shape(f"M{c-24},180 L{c+24},180 L{c+24},214 Q{c},236 {c-24},214 Z", BLUSH))
add(shape(f"M{c-56},236 L{c+56},236 L{c+62},284 C{c+66},296 {c+84},300 {c+94},304 L{c+98},{bench} L{c-98},{bench} L{c-94},304 C{c-84},300 {c-66},296 {c-62},284 Z", LEATHER))
add(line([(c-50,243),(c+50,243)], BRONZE, 4))
add(line([(c-49,242),(c-42,210)], LEATHER, 14)); add(line([(c+49,242),(c+42,210)], LEATHER, 14)); add("".join(f'<circle cx="{c+x}" cy="244" r="6.5" fill="{STRAW}"/>' for x in (-45,45)))
# head
add(shape(f"M{c-47},128 C{c-47},92 {c+47},92 {c+47},128 L{c+44},165 C{c+40},200 {c-40},200 {c-44},165 Z", SKIN))
add(f'<ellipse cx="{c-48}" cy="146" rx="8" ry="12" fill="{BLUSH}"/><ellipse cx="{c+48}" cy="146" rx="8" ry="12" fill="{BLUSH}"/>')
# beard and moustache
add(shape(f"M{c-47},138 C{c-43},158 {c-30},160 {c-22},162 L{c+22},162 C{c+30},160 {c+43},158 {c+47},138 C{c+52},184 {c+32},216 {c},224 C{c-32},216 {c-52},184 {c-47},138 Z", "#FFFFFF"))
add(shape(f"M{c},160 C{c-10},152 {c-28},156 {c-36},172 C{c-22},176 {c-8},174 {c},168 C{c+8},174 {c+22},176 {c+36},172 C{c+28},156 {c+10},152 {c},160 Z", SHADE))
add(f'<path d="M{c-12},178 Q{c},189 {c+12},178" fill="none" stroke="{BLUSH}" stroke-width="5" stroke-linecap="round"/>')
# eyes looking down at the work, brows, nose
for sx in (-1, 1):
    add(f'<ellipse cx="{c+sx*18}" cy="140" rx="4.8" ry="6" fill="{DEEP}"/>')
    add(f'<path d="M{c+sx*9},125 Q{c+sx*20},118 {c+sx*30},127" fill="none" stroke="#FFFFFF" stroke-width="7" stroke-linecap="round"/>')
add(f'<path d="M{c-7},150 Q{c},160 {c+7},150" fill="none" stroke="{BLUSH}" stroke-width="5" stroke-linecap="round"/>')
# cap
add(shape(f"M{c-54},118 C{c-60},62 {c+60},62 {c+54},118 Q{c},100 {c-54},118 Z", PURPLE))
add(shape(f"M{c-57},121 Q{c},96 {c+57},121 L{c+50},111 Q{c},88 {c-50},111 Z", "#5C2A57"))
# package and bench
add(shape(f"M{l},{t} L{l+66},{t} L{l+50},{t-20} L{l-22},{t-20} Z", BRONZE)); add(shape(f"M{r},{t} L{r-66},{t} L{r-50},{t-20} L{r+22},{t-20} Z", BRONZE))
add(f'<rect x="{l}" y="{t}" width="{r-l}" height="{bench-t}" fill="{STRAW}"/>')
add(line(curve, PURPLE, 13))
# his left arm, holding the chisel on the end of the curve
butt = (tip[0]+74, tip[1]-70)
mid = lambda a, b, k: (a[0]+(b[0]-a[0])*k, a[1]+(b[1]-a[1])*k)
hold = mid(tip, butt, .55)
e2 = (c+158,334)
add(line([e2,hold], SKIN, 30)); add(line([(c+78,246),e2], STEEL, 42)); add(line([mid(e2,hold,.16),mid(e2,hold,.3)], SHADE, 36, "").replace('stroke-linecap="round"','stroke-linecap="butt"'))
add(line([tip, mid(tip,butt,.5)], "#8AA0B4", 11)); add(line([mid(tip,butt,.42), butt], WOOD, 17))
add(f'<circle cx="{hold[0]:.1f}" cy="{hold[1]:.1f}" r="22" fill="{SKIN}"/>')
# his right arm, with the hammer raised
el, ha = (c-158,300), (c-150,214)
add(line([el, ha], SKIN, 30)); add(line([(c-78,246), el], STEEL, 42)); add(line([mid(el,ha,.24), mid(el,ha,.44)], SHADE, 36, "").replace('stroke-linecap="round"','stroke-linecap="butt"'))
a, b = (ha[0]-16, ha[1]+42), (ha[0]+34, ha[1]-90)
add(line([a, b], WOOD, 13))
ang = math.degrees(math.atan2(b[1]-a[1], b[0]-a[0]))+90
add(f'<g transform="translate({b[0]:.1f},{b[1]:.1f}) rotate({ang:.1f})"><path d="M-38,-17 L30,-17 L42,-12 L42,14 L30,19 L-38,19 Z" fill="{STEEL}"/><path d="M-38,-17 L-24,-17 L-24,19 L-38,19 Z" fill="{SHADE}"/></g>')
add(f'<circle cx="{ha[0]}" cy="{ha[1]}" r="22" fill="{SKIN}"/>')
figure = "\n".join(out_parts)
if variant == "tab":             # only the package, for browser tabs
    out_parts = [p for p in out_parts if p.startswith("<rect")]
    figure = (shape(f"M{l},{t} L{l+66},{t} L{l+50},{t-24} L{l-26},{t-24} Z", BRONZE) + shape(f"M{r},{t} L{r-66},{t} L{r-50},{t-24} L{r+26},{t-24} Z", BRONZE)
              + out_parts[0] + line(curve, PURPLE, 17))
low = 600 if icon else 419
desk = f'<rect x="0" y="{bench}" width="{W}" height="17" fill="#B9733A"/>'
name = "" if icon else f'<path d="{word("packsmith", W/2, 477, 62)}" fill="{STEEL}"/>'
move = 'transform="translate(%.1f 2) scale(1.2)"' % (-c*.2) if icon else ""
if variant == "tab": desk, move = "", 'transform="translate(%.1f -472) scale(2.2)"' % (-c*1.2)
svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" aria-label="packsmith">
<clipPath id="inside"><polygon points="{hexagon(16)}"/></clipPath>
<polygon points="{hexagon(0)}" fill="{DEEP}"/><polygon points="{hexagon(16)}" fill="{BLUE}"/>
<g clip-path="url(#inside)"><g {move}>
{figure}
{desk}
</g></g>
{name}
</svg>'''
open(out,"w").write(svg)
