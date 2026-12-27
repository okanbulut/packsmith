// The packsmith at work: a request comes in, a package is forged, and the scene
// closes into the logo. The shapes are those of data-raw/logo/make-logo.py.
// packsmithScene(seconds, clip) returns the picture at that moment as SVG.
(() => {
  const STRAW = "#F4C652", BRONZE = "#D27A2C", LEATHER = "#8C4A1F", PURPLE = "#7A3B74";
  const BLUE = "#23508A", DEEP = "#143259", STEEL = "#E6EDF3", SHADE = "#B9C6D3";
  const SKIN = "#E3A77C", BLUSH = "#C98658", WOOD = "#7B4A22", HOT = "#FFF0B5", GLOW = "#F28A2E";
  const C = 259.8, BENCH = 402;
  const NAME = "M106.6 490.6V485.1H111.9V455.9L106.0 453.9L107.8 448.2L116.6 451.2Q118.6 449.8 121.0 448.9Q123.3 448.1 125.4 448.1Q131.9 448.1 135.6 452.0Q139.3 456.0 139.3 462.9Q139.3 467.5 137.5 471.0Q135.7 474.4 132.4 476.3Q129.1 478.2 124.7 478.2Q121.5 478.2 118.9 477.5V485.1H124.1V490.6ZM124.6 472.6Q128.1 472.6 130.1 470.1Q132.0 467.5 132.0 463.0Q132.0 458.6 130.2 456.2Q128.4 453.8 125.0 453.8Q123.3 453.8 121.6 454.5Q120.0 455.1 118.8 456.1V471.5Q119.9 472.0 121.4 472.3Q123.0 472.6 124.6 472.6Z M164.6 475.7Q160.3 478.2 155.8 478.2Q150.0 478.2 147.0 475.9Q144.0 473.7 144.0 469.5Q143.9 460.8 155.4 460.8L162.3 460.8Q162.3 457.1 160.7 455.3Q159.2 453.5 156.7 453.5Q155.3 453.5 154.1 453.7Q152.9 453.9 151.7 454.2L151.2 457.3L145.3 456.5L146.5 449.9Q148.9 449.0 151.5 448.6Q154.1 448.1 156.9 448.1Q162.9 448.1 166.1 451.3Q169.3 454.5 169.3 460.7V471.0L174.6 472.7L172.7 478.5ZM155.5 465.4Q153.4 465.4 152.3 466.5Q151.2 467.5 151.2 469.3Q151.2 472.9 156.0 472.9Q159.4 472.9 162.3 471.1V465.4Z M197.5 454.1Q196.4 453.8 195.4 453.6Q194.4 453.5 193.4 453.5Q189.6 453.5 187.5 456.0Q185.5 458.5 185.5 463.4Q185.5 467.7 187.7 470.1Q189.9 472.5 193.1 472.5Q195.2 472.5 197.4 471.7Q199.5 470.9 201.6 469.4L204.5 473.7Q202.7 475.0 200.9 476.1Q199.2 477.1 197.3 477.6Q195.4 478.2 192.9 478.2Q188.5 478.2 185.2 476.5Q181.9 474.7 180.1 471.4Q178.3 468.1 178.3 463.4Q178.3 458.3 180.1 454.9Q181.8 451.5 185.2 449.8Q188.6 448.0 193.3 448.0Q195.7 448.0 198.1 448.5Q200.4 449.0 202.8 449.8L204.4 457.9L198.4 459.1Z M209.3 435.4 220.5 439.1V460.5H225.0L228.2 454.9H225.1V449.3H240.0V454.9H235.3L230.0 463.1L235.6 471.4H240.7V477.0H232.0L225.1 466.0H220.5V471.4H222.5V477.0H208.2V471.4H213.4V443.0L207.5 441.0Z M262.3 454.1Q261.3 453.7 260.1 453.5Q258.9 453.3 257.6 453.3Q255.4 453.3 253.7 454.1Q252.1 454.9 252.1 456.6Q252.1 458.0 253.1 458.8Q254.0 459.7 256.9 460.1L260.6 460.6Q265.4 461.3 267.6 463.3Q269.8 465.3 269.8 468.9Q269.8 472.0 268.1 474.1Q266.4 476.2 263.7 477.2Q260.9 478.2 257.6 478.2Q254.1 478.2 251.4 477.5Q248.6 476.7 246.4 475.4L245.3 468.9L251.1 467.9L251.8 471.3Q253.1 471.9 254.5 472.2Q255.8 472.6 257.3 472.6Q259.8 472.6 261.7 471.7Q263.5 470.8 263.5 469.1Q263.5 467.8 262.6 467.0Q261.7 466.1 258.8 465.8L255.3 465.3Q250.8 464.6 248.3 462.5Q245.8 460.4 245.8 456.9Q245.8 454.2 247.3 452.2Q248.8 450.2 251.4 449.2Q254.1 448.1 257.5 448.1Q260.4 448.1 262.9 448.8Q265.4 449.4 267.5 450.9L268.6 456.9L263.4 457.8Z M274.6 477.0V471.3H279.8V456.1L273.9 454.2L275.7 448.6L284.5 451.4Q286.5 449.8 288.9 449.0Q291.3 448.1 293.6 448.1Q296.2 448.1 298.4 449.0Q300.6 449.9 302.0 451.6Q303.8 450.1 306.2 449.1Q308.6 448.1 311.2 448.1Q317.0 448.1 319.6 450.9Q322.3 453.7 322.3 460.2V471.3H327.5V477.0H312.8V471.3H315.2V460.6Q315.2 457.1 314.1 455.6Q313.0 454.2 310.2 454.2Q308.8 454.2 307.2 454.8Q305.6 455.3 304.6 456.2V471.3H307.0V477.0H295.0V471.3H297.5V460.6Q297.5 457.1 296.4 455.6Q295.3 454.2 292.5 454.2Q291.1 454.2 289.5 454.8Q288.0 455.3 286.8 456.2V471.3H289.4V477.0Z M331.6 449.3H343.8V471.4H348.9V477.0H331.6V471.4H336.7V454.9H331.6ZM339.6 435.8Q341.5 435.8 342.7 437.0Q343.9 438.2 343.9 440.1Q343.9 442.1 342.7 443.2Q341.5 444.4 339.6 444.4Q337.7 444.4 336.5 443.2Q335.4 442.1 335.4 440.1Q335.4 438.2 336.5 437.0Q337.7 435.8 339.6 435.8Z M367.3 478.2Q364.3 478.2 362.0 477.0Q359.8 475.8 358.5 473.3Q357.3 470.9 357.3 466.9V454.9H352.1V449.3H357.3V444.0L364.1 441.9V449.3H371.6V454.9H364.1V464.9Q364.1 468.5 365.1 470.5Q366.0 472.5 368.2 472.5Q370.0 472.5 372.4 471.2L373.7 476.4Q372.3 477.1 370.6 477.6Q369.0 478.2 367.3 478.2Z M376.7 477.0V471.4H381.8V443.0L375.9 441.0L377.8 435.4L388.9 439.2V450.4Q392.8 448.1 397.8 448.1Q402.8 448.1 405.5 451.0Q408.1 453.9 408.1 459.5V471.4H413.4V477.0H398.5V471.4H401.1V460.4Q401.1 457.1 399.8 455.6Q398.5 454.0 395.6 454.0Q394.2 454.0 392.4 454.5Q390.5 454.9 388.9 455.7V471.4H391.5V477.0Z";

  // ---- When things happen, in seconds
  const TYPE = [1.4, 2.9], TILES = [3.75, 4.05], HITS = [5.15, 6.4, 7.35];
  const ENGRAVE = [8.65, 10.0], TAG = 10.1, CLOSE = 11.5, DONE = 12.8;
  const REQUEST = "Flag careless survey respondents";
  const CAPTIONS = [
    [0.8, 3.5, "You describe what you need"], [3.6, 5.75, "packsmith reuses what fits,"],
    [5.85, 7.95, "writes the rest,"], [8.05, 11.3, "and checks the numbers."]
  ];

  // ---- Movement
  const span = (t, a, b) => Math.min(1, Math.max(0, (t - a) / (b - a)));
  const soft = x => x * x * (3 - 2 * x);
  const fall = x => x * x * x;
  const spring = x => 1 + 2.7 * (x - 1) ** 3 + 1.7 * (x - 1) ** 2;
  const mix = (a, b, k) => Array.isArray(a) ? a.map((v, i) => v + (b[i] - v) * k) : a + (b - a) * k;
  // keys: [time, value, ease used to get there]
  const track = (t, keys) => {
    let i = keys.findIndex(k => t < k[0]);
    if (i === 0) return keys[0][1];
    if (i < 0) return keys[keys.length - 1][1];
    const [from, to] = [keys[i - 1], keys[i]];
    return mix(from[1], to[1], (to[2] || soft)(span(t, from[0], to[0])));
  };
  const colour = (a, b, k) => {
    const n = s => [1, 3, 5].map(i => parseInt(s.slice(i, i + 2), 16));
    return `rgb(${mix(n(a), n(b), k).map(Math.round)})`;
  };
  // the shake after each blow
  const jolt = t => HITS.reduce((sum, h) => {
    const d = t - h;
    return sum + (d > 0 && d < .5 ? Math.exp(-9 * d) * Math.cos(38 * d) : 0);
  }, 0);

  // ---- Drawing
  const n = x => x.toFixed(1);
  const line = (points, stroke, width, extra = "") =>
    `<path d="M${points.map(p => n(p[0]) + "," + n(p[1])).join(" L")}" fill="none" stroke="${stroke}" stroke-width="${width}" stroke-linecap="round" stroke-linejoin="round" ${extra}/>`;
  const shape = (d, fill, extra = "") => `<path d="${d}" fill="${fill}" ${extra}/>`;
  const dot = (x, y, r, fill, extra = "") => `<circle cx="${n(x)}" cy="${n(y)}" r="${n(r)}" fill="${fill}" ${extra}/>`;
  const label = (text, x, y, size, fill, font, extra = "") =>
    `<text x="${n(x)}" y="${n(y)}" font-size="${size}" fill="${fill}" text-anchor="middle" style="font-family:${font}" ${extra}>${text.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;")}</text>`;
  const HEADING = "Podkova,Georgia,serif;font-weight:700", BODY = "Commissioner,sans-serif;font-weight:600";
  const CODE = "'Fira Mono',monospace";
  const hexagon = r => [0, 60, 120, 180, 240, 300].map(a => {
    const w = a * Math.PI / 180;
    return n(C + r * Math.sin(w)) + "," + n(300 - r * Math.cos(w));
  }).join(" ");

  // the curve on the box, an item characteristic curve
  const logistic = x => 1 / (1 + Math.exp(-9 * (x - .5)));
  const curve = k => [C - 50 + 98 * k,
    BENCH - 17 - 48 * (logistic(k) - logistic(0)) / (logistic(1) - logistic(0))];
  const curveTo = k => Array.from({length: 49}, (_, i) => curve(k * i / 48));

  function body() {
    return shape(`M${C-92},${BENCH} L${C-92},268 C${C-92},226 ${C-60},214 ${C-30},208 L${C+30},208 C${C+60},214 ${C+92},226 ${C+92},268 L${C+92},${BENCH} Z`, STEEL)
      + shape(`M${C-24},180 L${C+24},180 L${C+24},214 Q${C},236 ${C-24},214 Z`, BLUSH)
      + shape(`M${C-56},236 L${C+56},236 L${C+62},284 C${C+66},296 ${C+84},300 ${C+94},304 L${C+98},${BENCH} L${C-98},${BENCH} L${C-94},304 C${C-84},300 ${C-66},296 ${C-62},284 Z`, LEATHER)
      + line([[C-50,243],[C+50,243]], BRONZE, 4)
      + line([[C-49,242],[C-42,210]], LEATHER, 14) + line([[C+49,242],[C+42,210]], LEATHER, 14)
      + dot(C-45, 244, 6.5, STRAW) + dot(C+45, 244, 6.5, STRAW);
  }

  function head(t) {
    const shake = jolt(t);
    // [sideways, down, tilt, gaze sideways, gaze down, brows up, smile]
    const LOGO = [0, 0, 0, 0, 0, 0, 0], READ = [0, -4, -2.5, 1, -5, 5, .2];
    const WORK = [0, 6, 1.5, 0, 4, -1, 0], PROUD = [0, -2, 0, 0, 0, 5, 1];
    const p = track(t, [[0, LOGO], [.8, LOGO], [1.2, READ], [2.95, READ], [3.15, [0, 8, 0, 0, 1, 2, .6]],
      [3.4, [0, -2, 0, 0, 0, 3, .6]], [3.8, WORK], [7.7, WORK], [8.0, PROUD], [8.25, PROUD],
      [8.65, [-5, 9, -3, -3, 5, 0, 0]], [10.0, [4, 8, 3, 3, 4, 0, .2]], [10.3, PROUD], [11.3, PROUD], [12.2, LOGO]]);
    const [dx, down, tilt, gx, gy, up, smile] = p;
    const blink = [1.15, 3.55, 8.15, 10.9].some(b => t > b && t < b + .13) ? .12 : 1;
    let s = shape(`M${C-47},128 C${C-47},92 ${C+47},92 ${C+47},128 L${C+44},165 C${C+40},200 ${C-40},200 ${C-44},165 Z`, SKIN);
    for (const x of [-48, 48]) s += `<ellipse cx="${C+x}" cy="146" rx="8" ry="12" fill="${BLUSH}"/>`;
    s += shape(`M${C-47},138 C${C-43},158 ${C-30},160 ${C-22},162 L${C+22},162 C${C+30},160 ${C+43},158 ${C+47},138 C${C+52},184 ${C+32},216 ${C},224 C${C-32},216 ${C-52},184 ${C-47},138 Z`, "#FFFFFF")
      + shape(`M${C},160 C${C-10},152 ${C-28},156 ${C-36},172 C${C-22},176 ${C-8},174 ${C},168 C${C+8},174 ${C+22},176 ${C+36},172 C${C+28},156 ${C+10},152 ${C},160 Z`, SHADE)
      + `<path d="M${n(C-12-4*smile)},178 Q${C},${n(189+9*smile)} ${n(C+12+4*smile)},178" fill="none" stroke="${BLUSH}" stroke-width="5" stroke-linecap="round"/>`;
    for (const side of [-1, 1]) {
      s += `<ellipse cx="${n(C+side*18+gx)}" cy="${n(140+gy)}" rx="4.8" ry="${n(6*blink)}" fill="${DEEP}"/>`
        + `<path d="M${C+side*9},${n(125-up)} Q${C+side*20},${n(118-up*1.4)} ${C+side*30},${n(127-up)}" fill="none" stroke="#FFFFFF" stroke-width="7" stroke-linecap="round"/>`;
    }
    s += `<path d="M${C-7},150 Q${C},160 ${C+7},150" fill="none" stroke="${BLUSH}" stroke-width="5" stroke-linecap="round"/>`
      + shape(`M${C-54},118 C${C-60},62 ${C+60},62 ${C+54},118 Q${C},100 ${C-54},118 Z`, PURPLE)
      + shape(`M${C-57},121 Q${C},96 ${C+57},121 L${C+50},111 Q${C},88 ${C-50},111 Z`, "#5C2A57");
    return `<g transform="translate(${n(dx)} ${n(down + 4 * shake)}) rotate(${n(tilt)} ${C} 205)">${s}</g>`;
  }

  // a box: width, height, how far the flaps are open, colours
  function box(w, h, flap, front, side) {
    const l = C - w / 2, r = C + w / 2, t = BENCH - h, up = 20 * flap;
    return (flap > .02 ? shape(`M${l},${t} L${l+66},${t} L${l+66-16*flap},${t-up} L${l-22*flap},${t-up} Z`, side)
        + shape(`M${r},${t} L${r-66},${t} L${r-66+16*flap},${t-up} L${r+22*flap},${t-up} Z`, side) : "")
      + `<rect x="${n(l)}" y="${n(t)}" width="${n(w)}" height="${n(h)}" fill="${front}"/>`;
  }

  function work(t) {
    const [one, two, three] = HITS;
    if (t < 1) {                                   // the logo's package is put away
      const k = 1 - soft(span(t, .15, .6));
      return k > 0 ? `<g transform="translate(${C} ${BENCH}) scale(${k}) translate(${-C} ${-BENCH})">${box(140, 84, 1, STRAW, BRONZE)}${line(curveTo(1), PURPLE, 13)}</g>` : "";
    }
    if (t < one) {                                 // existing packages land on the bench
      const tile = (at, name, floor, fill, ink) => {
        if (t < at) return "";
        const k = span(t, at, at + .26), d = t - at - .26;
        const y = mix(-260, 0, fall(k)) - (d > 0 && d < .2 ? 9 * Math.sin(Math.PI * d / .2) : 0);
        return `<g transform="translate(0 ${n(y - floor)})"><rect x="${C-64}" y="${BENCH-38}" width="128" height="38" fill="${fill}"/>${label(name, C, BENCH - 12, 23, ink, CODE)}</g>`;
      };
      return tile(TILES[0], "stats", 0, PURPLE, "#fff") + tile(TILES[1], "careless", 38, STRAW, DEEP);
    }
    const heat = track(t, [[one, 1], [two - .05, .55], [two, 1], [three - .05, .5], [three, .8], [three + .9, 0]]);
    let w, h, flap = 0;
    if (t < two) { const k = spring(span(t, one, one + .3)); w = mix(150, 176, k); h = mix(18, 26, k); }
    else if (t < three) { const k = spring(span(t, two, two + .32)); w = mix(182, 152, k); h = mix(18, 56, k); }
    else {
      const k = spring(span(t, three, three + .32));
      w = mix(158, 140, k); h = mix(46, 84, k); flap = spring(span(t, three + .16, three + .5)) * (t > three + .16);
    }
    const front = heat > .5 ? colour(GLOW, HOT, (heat - .5) * 2) : colour(STRAW, GLOW, heat * 2);
    let s = "";
    if (heat > 0) s += `<ellipse cx="${C}" cy="${n(BENCH - h / 2)}" rx="${n(w * .95)}" ry="${n(h * .7 + 42)}" fill="url(#smith-heat)" opacity="${n(heat * 10) / 10}"/>`;
    s += box(w, h, flap, front, colour(BRONZE, GLOW, heat));
    const guide = span(t, 8.05, 8.45);
    if (guide > 0) s += line(curveTo(guide), LEATHER, 4, 'stroke-dasharray="1 9"');
    const cut = soft(span(t, ...ENGRAVE));
    if (cut > 0) s += line(curveTo(cut), PURPLE, 13);
    return s;
  }

  const part = (a, b, k) => mix(a, b, k);
  function sleeve(elbow, hand, from, to) {
    return line([part(elbow, hand, from), part(elbow, hand, to)], SHADE, 36).replace('stroke-linecap="round"', 'stroke-linecap="butt"');
  }

  // his left arm, with the chisel: [elbow, tip of the chisel]
  function chiselArm(t) {
    const LOGO = [158, 334, 48, 337], REST = [182, 312, 98, 398], START = [92, 360, -50, 385];
    const [a, b] = ENGRAVE;
    let p = track(t, [[0, LOGO], [.75, REST], [b - 1.95, REST], [a - .03, START]]);
    if (t > a) { const k = soft(span(t, a, b)), at = curve(k); p = [mix(92, 158, k), mix(360, 334, k), at[0] - C, at[1]]; }
    const lift = 46 * Math.sin(Math.PI * span(t, b - 1.95, a - .03));
    const tip = [C + p[2], p[3] - lift], elbow = [C + p[0], p[1] - lift * .3];
    const butt = [tip[0] + 74, tip[1] - 70], hold = part(tip, butt, .55);
    return line([elbow, hold], SKIN, 30) + line([[C+78,246], elbow], STEEL, 42) + sleeve(elbow, hold, .16, .3)
      + line([tip, part(tip, butt, .5)], "#8AA0B4", 11) + line([part(tip, butt, .42), butt], WOOD, 17)
      + dot(hold[0], hold[1], 22, SKIN);
  }

  // his right arm, with the hammer: [elbow, hand, angle of the hammer]
  function hammerArm(t) {
    const LOGO = [-158, 300, -150, 214, 20.7], REST = [-160, 306, -152, 232, 12], UP = [-168, 288, -166, 194, -30];
    const HOVER = [-170, 280, -148, 246, 36], hit = top => [-172, top - 114, -116, top - 42, 90];
    const keys = [[0, LOGO], [.8, REST], [HITS[0] - .8, REST]];
    HITS.forEach((h, i) => {
      const pose = hit(i < 2 ? 384 : 356);
      keys.push([h - .13, UP], [h, pose, fall], [h + .06, pose], [h + .34, HOVER, spring]);
    });
    keys.push([HITS[2] + 1, REST], [10.9, REST], [11.9, LOGO, spring]);
    const p = track(t, keys), elbow = [C + p[0], p[1]], hand = [C + p[2], p[3]];
    const w = p[4] * Math.PI / 180, along = [Math.sin(w), -Math.cos(w)];
    const a = [hand[0] - 45 * along[0], hand[1] - 45 * along[1]], b = [hand[0] + 96 * along[0], hand[1] + 96 * along[1]];
    return line([elbow, hand], SKIN, 30) + line([[C-78,246], elbow], STEEL, 42) + sleeve(elbow, hand, .24, .44)
      + line([a, b], WOOD, 13)
      + `<g transform="translate(${n(b[0])} ${n(b[1])}) rotate(${n(p[4])})">${shape("M-38,-17 L30,-17 L42,-12 L42,14 L30,19 L-38,19 Z", STEEL)}${shape("M-38,-17 L-24,-17 L-24,19 L-38,19 Z", SHADE)}</g>`
      + dot(hand[0], hand[1], 22, SKIN);
  }

  // sparks; when he writes, they are bits of R
  const GLYPHS = ["<-", "( )", "{ }", "~", "|>", "[ ]", "<-", "::"];
  function sparks(t) {
    let s = "";
    HITS.forEach((h, i) => {
      const d = t - h, top = i < 2 ? 384 : 356, x0 = C - 20;
      if (d < 0 || d > .95) return;
      if (d < .1) s += `<ellipse cx="${x0}" cy="${top}" rx="${n(40 + 700 * d)}" ry="${n(12 + 90 * d)}" fill="${HOT}" opacity="${n(9 - 80 * d) / 10}"/>`;
      for (let j = 0; j < 22; j++) {
        const r = q => { const v = Math.sin((i * 31 + j) * 12.9898 + q * 78.233) * 43758.5453; return v - Math.floor(v); };
        const glyph = i > 0 && j < GLYPHS.length, life = glyph ? .95 : .35 + .35 * r(3);
        if (d > life) continue;
        const angle = glyph ? Math.PI * (1.08 + .84 * (j + .5) / GLYPHS.length) : Math.PI * (1.02 + .96 * r(1));
        const speed = glyph ? 330 + 90 * r(2) : 260 + 380 * r(2);
        const at = q => [x0 + Math.cos(angle) * speed * q, top + Math.sin(angle) * speed * q + 330 * q * q];
        const p = at(d), fade = Math.min(1, (1 - d / life) * 2.2);
        s += glyph
          ? `<g transform="translate(${n(p[0])} ${n(p[1])}) rotate(${n((r(4) - .5) * 90 * d)})" opacity="${fade.toFixed(2)}">${label(GLYPHS[j], 0, 0, 36, j % 2 ? STRAW : "#fff", CODE)}</g>`
          : line([at(Math.max(0, d - .035)), p], j % 3 ? STRAW : HOT, 4, `opacity="${fade.toFixed(2)}"`);
      }
    });
    return s;
  }

  function tag(t) {
    const k = spring(span(t, TAG, TAG + .3)) * (1 - soft(span(t, 11.15, 11.4)));
    if (t < TAG || k <= 0) return "";
    return `<g transform="translate(${C+210} 196) rotate(5) scale(${k.toFixed(3)})"><rect x="-84" y="-25" width="168" height="50" rx="5" fill="#fff"/>`
      + line([[-68, 1], [-60, 9], [-46, -9]], BLUE, 6) + label("matched", 19, 9, 27, BLUE, BODY) + "</g>";
  }

  function request(t) {
    const inn = spring(span(t, .75, 1.2)), out = fall(span(t, 11.15, 11.5));
    if (t < .75 || out >= 1) return "";
    const typed = REQUEST.slice(0, Math.round(REQUEST.length * span(t, ...TYPE)));
    const cursor = t < TYPE[1] + .5 && (t * 2.4 % 1 < .6 || (t > TYPE[0] && t < TYPE[1]));
    return `<g transform="translate(540 ${n(mix(-140, 108, inn) - 260 * out)}) rotate(${n(-1 + 1.4 * jolt(t))} 0 -44)">`
      + `<rect x="-460" y="-60" width="920" height="120" rx="5" fill="#fff"/>` + dot(0, -44, 8, BRONZE)
      + `<text x="-412" y="27" font-size="56" fill="${DEEP}" style="font-family:${BODY}">${typed}<tspan fill="${BRONZE}" style="font-weight:400">${cursor ? "|" : ""}</tspan></text></g>`;
  }

  function scene(t, clip = false) {
    // the frame opens from the logo and closes into it again
    const open = soft(span(t, .1, .85)) * (1 - soft(span(t, CLOSE - .2, CLOSE + .75)));
    const small = clip && t > 6;                   // the clip leaves room for the address
    const scale = mix(small ? 1.25 : 1.75, 1.75, open), shift = mix(small ? 430 : 540, 621.5, open);
    const reach = 1 + 2.2 * open, name = 1 - span(open, 0, .35), shake = 3 * jolt(t);
    let s = `<defs><clipPath id="smith-frame"><polygon points="${hexagon(300 * reach - 16)}"/></clipPath>`
      + `<radialGradient id="smith-heat"><stop offset="0" stop-color="${GLOW}" stop-opacity=".75"/><stop offset="1" stop-color="${GLOW}" stop-opacity="0"/></radialGradient></defs>`;
    if (clip) s += `<rect width="1080" height="1080" fill="${STEEL}"/>`;
    s += `<g transform="translate(540 ${n(shift + shake)}) scale(${scale.toFixed(4)}) translate(${-C} -300)">`
      + `<polygon points="${hexagon(300 * reach)}" fill="${DEEP}"/><polygon points="${hexagon(300 * reach - 16)}" fill="${BLUE}"/>`
      + `<g clip-path="url(#smith-frame)">${body()}${head(t)}${work(t)}${chiselArm(t)}${hammerArm(t)}`
      + `<rect x="-200" y="${BENCH}" width="920" height="17" fill="#B9733A"/>${sparks(t)}${tag(t)}</g>`
      + (name > 0 ? shape(NAME, STEEL, `opacity="${name.toFixed(2)}"`) : "") + "</g>" + request(t);
    for (const [from, to, text] of CAPTIONS) {
      const k = span(t, from, from + .25) * (1 - span(t, to - .1, to));
      if (k > 0) s += label(text, 540, 948, 70, "#fff", HEADING, `opacity="${k.toFixed(2)}"`);
    }
    if (clip) {
      const k = soft(span(t, DONE - .3, DONE + .1));
      if (k > 0) s += `<g opacity="${k.toFixed(2)}">${label("R packages, made to order", 540, 910, 70, DEEP, HEADING)}${label("okanbulut.com/packsmith", 540, 988, 42, BLUE, BODY)}</g>`;
    }
    return s;
  }

  window.packsmithScene = scene;

  // ---- On the home page: play once, then rest on the logo
  const place = document.getElementById("smith");
  if (!place) return;
  place.insertAdjacentHTML("beforeend", `<svg viewBox="0 0 1080 1080" role="img" aria-label="Animation: the packsmith reads the request '${REQUEST}', forges two existing packages into a new one, engraves a curve on it, and marks it as matched." hidden></svg><button type="button">Play</button>`);
  const picture = place.querySelector("svg"), button = place.querySelector("button");
  let playing = false, now = 0, last;
  function frame(stamp) {
    if (!playing) return;
    now += Math.min(.1, (stamp - (last ?? stamp)) / 1000);
    last = stamp;
    picture.innerHTML = scene(Math.min(now, DONE));
    if (now >= DONE) { playing = false; now = 0; button.textContent = "Play again"; }
    else requestAnimationFrame(frame);
  }
  function play() {
    playing = true; last = undefined; button.textContent = "Pause";
    picture.removeAttribute("hidden");
    place.classList.add("started");
    requestAnimationFrame(frame);
  }
  button.addEventListener("click", () => {
    if (!playing) return play();
    playing = false; button.textContent = "Continue";
  });
  // visitors who asked for less movement start it themselves
  if (matchMedia("(prefers-reduced-motion: reduce)").matches) return;
  const seen = new IntersectionObserver(entries => {
    if (!entries.some(e => e.isIntersecting)) return;
    seen.disconnect();
    document.fonts.ready.then(() => { if (!playing && now === 0) play(); });
  }, {threshold: .5});
  seen.observe(place);
})();
