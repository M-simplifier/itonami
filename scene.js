/* Bellwater — hand drawn with paths, washes and a seeded stippling brush.
   Classic script for the stand-alone studio and the web demo. No render loop or IO.
   Give the canvas a CSS size. draw() returns click targets in CSS pixels. */
(() => {
  "use strict";

  const W = 1000, H = 600, TAU = Math.PI * 2;
  const { sin, cos, abs, min, max, floor, round, sqrt } = Math;
  const ink = "#142838", coal = "#202635", honey = "#ffcf81", cream = "#fff0bc";
  const clamp = (n, lo = 0, hi = 1) => min(hi, max(lo, n));
  const mix = (a, b, t) => a + (b - a) * t;
  const sites = {
    mill: [21, 30], bell: [34, 34], bridge: [51, 31], bakery: [75, 31],
    house: [88, 39], market: [11, 42], pier: [32, 45], landing: [68, 45]
  };
  // Places are authored at the foot of each building. Include the facade when picking.
  const landmarks = new Map(Object.entries({
    mill:[174,218,126],bell:[356,295,75],pier:[300,445,69],landing:[700,445,69],
    bakery:[765,220,126],house:[905,332,99],market:[71,382,89],bridge:[510,310,84]
  }));
  const scenery = new WeakMap(), histories = new WeakMap();
  const paths = new Map();
  let ctx, seed;

  function random() {
    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    return seed / 4294967296;
  }
  const jitter = n => n * (random() * 2 - 1);
  const choose = xs => xs[floor(random() * xs.length)];
  function hash(s) {
    let n = 5381;
    for (const ch of s) n = (Math.imul(n, 33) ^ ch.codePointAt(0)) >>> 0;
    return n;
  }
  function gradient(g, colors) {
    colors.forEach((v, i) => g.addColorStop(i / (colors.length - 1), v));
    return g;
  }
  const wash = (y1, y2, ...colors) => gradient(ctx.createLinearGradient(0, y1, 0, y2), colors);
  function box(x, y, w, h, c) {
    ctx.fillStyle = c; ctx.fillRect(x, y, w, h);
  }
  function fill(c, line, width, shape) {
    if (c) {
      ctx.fillStyle = c;
      if (shape) ctx.fill(shape); else ctx.fill();
    }
    if (line) {
      ctx.strokeStyle = line; ctx.lineWidth = width;
      if (shape) ctx.stroke(shape); else ctx.stroke();
    }
  }
  function oval(x, y, w, h, c, edge, lw = 1, theta = 0) {
    ctx.beginPath(); ctx.ellipse(x, y, w, h, theta, 0, TAU);
    fill(c, edge, lw);
  }
  function dot(x, y, r, c, edge, lw) { oval(x, y, r, r, c, edge, lw); }
  function glow(x, y, radius, color, scaleY = 1) {
    ctx.save(); ctx.translate(x, y); ctx.scale(1, scaleY);
    const g = gradient(ctx.createRadialGradient(0, 0, 0, 0, 0, radius), [color, color.slice(0, 7) + "00"]);
    box(-radius, -radius, radius * 2, radius * 2, g);
    ctx.restore();
  }
  function points(p, closed) {
    ctx.beginPath(); ctx.moveTo(p[0], p[1]);
    for (let i = 2; i < p.length; i += 2) ctx.lineTo(p[i], p[i + 1]);
    if (closed) ctx.closePath();
  }
  function poly(p, c, edge, width = 1) {
    points(p, true); fill(c, edge, width);
  }
  function stroke(c, lw, ...p) {
    points(p, false); fill(null, c, lw);
  }
  function path(d, c, edge, lw = 1) {
    let p = paths.get(d);
    if (!p) { p = new Path2D(d); paths.set(d, p); }
    fill(c, edge, lw, p);
  }
  function local(x, y, sx = 1, sy = sx, angle = 0) {
    ctx.save(); ctx.translate(x, y); ctx.scale(sx, sy);
    if (angle) ctx.rotate(angle);
  }
  function finish() { ctx.restore(); }
  function style() {
    ctx.lineJoin = "round"; ctx.lineCap = "round";
  }

  // Dry brush marks and speckles are baked into the background once.
  function grain() {
    const paper = document.createElement("canvas");
    paper.width = paper.height = 193;
    const brush = paper.getContext("2d"), sheet = brush.createImageData(193, 193);
    for (let i = 0; i < sheet.data.length; i += 4) {
      const v = random() < 0.5 ? 255 : 0;
      sheet.data[i] = sheet.data[i + 1] = sheet.data[i + 2] = v;
      sheet.data[i + 3] = floor(15 * random());
    }
    brush.putImageData(sheet, 0, 0);
    ctx.save(); ctx.resetTransform();
    box(0, 0, ctx.canvas.width, ctx.canvas.height, ctx.createPattern(paper, "repeat"));
    ctx.restore();
  }
  function star(x, y, r, c) {
    poly([x, y - r, x + .18*r, y - .18*r, x + .8*r, y, x + .17*r, y + .14*r,
          x, y + r, x - .17*r, y + .13*r, x - .8*r, y, x - .16*r, y - .13*r], c);
  }
  function cloud(x, y, s, c) {
    local(x, y, s);
    path("M-99 3Q-93 0-65 0Q-57-5-33-3C-24-9-21-14-8-12C0-26 24-29 37-12Q45-14 56-7Q67-9 75-3L111 0L38 3L72 5L-29 6L-10 3Z", c);
    stroke(c, 1.6, -55, 9, 18, 9); stroke(c, 1.5, 81, 3, 131, 2);
    finish();
  }
  function ridge(peaks, sky, base, pines) {
    const contour = [], trees = [];
    for (let x = -5, i = 0; x <= 1005; x += 4) {
      while (i + 4 < peaks.length && x > peaks[i+2]) i += 2;
      const y = mix(peaks[i+1], peaks[i+3], (x - peaks[i]) / (peaks[i+2] - peaks[i])) + jitter(1.9);
      contour.push(x, y);
      if (pines && random() > .2) {
        const h = 3 + random() * pines;
        trees.push([x - h * .21, y + 5, x, y - h, x + h * .3, y + 5]);
      }
    }
    const color = wash(80, 208, sky, base);
    poly([...contour, 1010, 225, -10, 225], color);
    for (const p of trees) poly(p, color);
  }
  function horizon() {
    box(0, 0, W, 226, wash(0, 190, "#293f64", "#698299", "#e79b83", "#ffd089"));
    glow(535, 119, 286, "#ffc48970", .8);
    for (let i = 0; i < 99; i++) {
      const x = random() * W, y = random() * 116;
      dot(x, y, random() * 1.2, choose(["#ffe3adab", "#fff9d8", "#ffca9340"]));
      if (i % 16 === 0) star(x, y, 3.2, "#ffedb9");
    }
    cloud(318, 58, .86, "#f9af9466"); cloud(760, 41, 1.25, "#c7919038");
    cloud(180, 37, 1.27, "#f9a99444"); cloud(430, 104, .86, "#ffd19670");
    cloud(621, 84, .74, "#ffd99a8c"); cloud(893, 91, 1.74, "#ffa17266");
    glow(554, 74, 107, "#ffd680a1"); glow(554, 74, 49, "#fff2b9ad");
    dot(554, 74, 32, wash(44, 104, "#fffbd7", "#ffdd92"));
    cloud(505, 97, .49, "#ffe097ce");
    for (let i = 0; i < 80; i++) {
      const x = random() * W, y = 66 + random() * 99;
      stroke("#ffd19442", random() * 2, x, y, x + 5 + random() * 47, y - .7);
    }
    ridge([0,64,142,90,277,75,327,98,371,81,512,143,604,117,642,104,731,117,904,54,1006,61], "#816d88", "#d59686");
    ridge([0,97,124,75,230,105,285,93,383,142,423,132,524,166,630,125,664,130,820,90,1006,101], "#545d78", "#c28c84", 6);
    ridge([0,95,250,124,326,145,365,138,486,170,535,177,602,152,643,155,759,97,849,117,1006,75], "#30485f", "#82717b", 13);
    for (let i = 0; i < 54; i++) {
      const x = random() * W;
      const y = 193 + jitter(4) - abs(x - 515) * .07;
      const w = 9 + random() * 23, h = 8 + random() * 15;
      const c = choose(["#745d63", "#625564", "#875f62", "#956c69"]);
      box(x, y-h, w, h + 19, c);
      poly([x - 4, y - h, x + w*.5, y - h*1.6, x + w + 4, y - h], "#414359");
      for (let j = 0; j < 3; j++) if (random() < .75) {
        box(x + 3 + j * (w-6) / 3, y - h + 4, 2.8, 4, choose([cream, "#ffa452", "#f98c5c"]));
      }
    }
    // A high roof against the apricot sky.
    local(433, 190);
    stroke("#443d52", 2.4, 0, 0, 0, -81); dot(0, -73, 2.2, "#443d52");
    for (let j = 0; j < 3; j++) {
      local(0, -j*17, 1-j*.19);
      box(-13, -23, 26, 27, "#694f59");
      for (let i = 0; i < 5; i++) box(-11 + i*5, -18, 2.2, 7, "#ffc277");
      path("M-28-25Q-15-21 0-41Q13-23 28-25Q23-19 17-19L-17-19Q-25-20-28-25Z", "#3e4054");
      finish();
    }
    finish();
    glow(528, 192, 186, "#ffb87869", .27);
    for (const [x, y, s] of [[390, 79, .9], [407, 67, .7], [419, 80, .6], [445, 66, .5], [466, 62, .35]]) {
      local(x, y, s); path("M-9-3Q-4-5 0 1Q4-5 10-4Q2-2 0 4Q-3 0-9-3Z", "#333954"); finish();
    }
  }

  const cedar = ["#132f38", "#214843", "#376052", "#729062"];
  const cherry = ["#422f3b", "#743b3c", "#ae4b3b", "#ee904a"];
  const moss = ["#223637", "#465a43", "#747643", "#c0a34e"];
  const shade = ["#102532", "#14353d", "#1c4747", "#397061"];
  function leaves(x, y, w, h, palette, count = 55) {
    oval(x, y, w * .9, h * .8, palette[0]);
    for (let j = 0; j < count; j++) {
      const a = random() * TAU, d = sqrt(random());
      const dx = cos(a) * w * d, dy = sin(a) * h * d, size = (.05 + random() * .23) * min(w, h);
      const band = clamp(floor(1.05 - 1.47 * dy/h + jitter(.76)), 0, 3);
      oval(x + dx, y + dy, size * 1.45, size, palette[band], null, 0, a + .7);
    }
    for (let j = 0; j < count; j++) {
      const a = random() * TAU, d = sqrt(random());
      const dx = cos(a) * w * d, dy = sin(a) * h * d, size = (1 + random() * 2.6) * min(1.7, h / 17);
      const color = palette[clamp(floor(1.55 - 1.14 * dy/h + jitter(1.5)), 0, 3)];
      stroke(color, size * .8, x + dx, y + dy, x + dx + size * jitter(1.6), y + dy - size);
    }
  }
  function tree(x, y, s, pal) {
    local(x, y, s);
    path("M-9 0Q-2-22-6-50L-38-89L-6-62L-9-105L1-70L34-104L4-55Q-2-18 10 0Z", "#26303c");
    path("M4-5Q-1-34 2-54L22-82", null, "#ae6942", 1.7);
    for (const [u, v, w] of [[-26,-71,29],[27,-63,28],[36,-91,25],[-36,-95,25],[0,-91,33],[12,-116,30],[-18,-116,19]]) {
      leaves(u,v,w,w*.84,pal,46);
    }
    finish();
  }
  function meadow(x,y,s, flowers) {
    local(x,y,s);
    for (let i = 0; i < 19; i++) {
      const u = jitter(18), v = jitter(3), length = 3 + random() * 19;
      const a = u * .42 + jitter(4);
      poly([u-1.7,v,u+a,v-length,u+1.7,v], choose(["#317064","#516a46","#8a924d","#a4a65e","#235247"]));
      if (flowers && random() < .32) {
        const c = choose(["#ffae42","#e85d40","#ffe5a0","#efa253"]);
        dot(u+a,v-length,1.5+random()*1.5,c);
      }
    }
    finish();
  }

  // In silhouette the river opens towards us like a fan.
  const leftBank = [482,409,389,352,324,280,266,220,181,135];
  const rightBank = [548,577,635,668,692,740,753,796,830,894];
  function edge(y, west) {
    const a = west ? leftBank : rightBank, u = clamp((y - 190) / 50, 0, 8.99), i = floor(u);
    return mix(a[i], a[i+1], u-i);
  }
  function shore(west) {
    const sign = west ? 1 : -1, border = west ? -20 : 1020;
    const shorePoint = (y, f) => edge(y, west) - sign * f * y * .054;
    const land = [border,190], rock = [border,190];
    for (let y = 190; y <= 641; y += 10) {
      land.push(shorePoint(y,1) + jitter(2), y);
      rock.push(shorePoint(y,0), y);
    }
    rock.push(border,642); land.push(border,642);
    poly(rock, "#233140");
    points(rock, true); ctx.save(); ctx.clip();
    for (let y = 190; y < 630; y += y*.022) {
      const h = y * .02, x = edge(y,west);
      for (let j = 0; j < 4; j++) {
        const a = x - j*h*sign;
        poly([a,y,a+h*sign,y+1,a+h*sign*.4,y+h,a-h*sign*.6,y+h],choose(["#374750","#45505a","#535259","#5d585d"]));
      }
      stroke("#daa66d88",1,x-5*sign,y,x+sign,y);
    }
    ctx.restore();
    poly(land, wash(190, 610, "#3c5350", "#647355", "#697348", "#173c41"));
    for (let i = 0; i < 370; i++) {
      const y = 220 + random()*400, x = shorePoint(y,1.4) - random()*190*sign;
      oval(x, y, 1+random()*13, 1+random()*4, choose(["#233e462f","#413b3033","#afbf6345","#e2b15840"]));
    }
    const ways = west
      ? [[-20,433,111,414,199,383,292,343,394,327], [93,256,176,281,241,317,259,384,274,449], [106,414,173,474,128,575]]
      : [[1030,436,882,395,786,338,705,319,630,326], [833,252,761,306,757,394,716,451], [881,395,858,468,928,566]];
    for (const way of ways) {
      stroke("#33443799",56,...way); stroke("#9a8059",51,...way);
      stroke("#b59667",44,...way);
      for (let j = 0; j + 3 < way.length; j += 2) {
        for (let k = 0; k < 44; k++) {
          const t = random(), dx = mix(way[j],way[j+2],t), dy = mix(way[j+1],way[j+3],t);
          oval(dx+jitter(19),dy+jitter(18),3+random()*7,1+random()*2,choose(["#e7bf8177","#70544550","#cda36d90"]));
        }
      }
    }
    for (let y = 214; y < 623; y += 4 + random() * 13) {
      if (abs(y - 317)<30 || abs(y - 452)<22) continue;
      const x = shorePoint(y, 1.22);
      meadow(x, y, y*.0019, random() < .6);
    }
  }
  function landscape() {
    horizon();
    box(0,190,W,416,wash(190,610,"#cf9990","#598899","#366977","#244f65","#112f49"));
    glow(535,284,117,"#ffb86576",3.8);
    for (let i=0; i<1300; i++) {
      const y=190+410*random(), x=edge(y,true)+(edge(y,false)-edge(y,true))*random();
      const c = choose(["#1634457d","#1e394e63","#9dd1c73a","#a1eaec39","#87beb962"]);
      oval(x,y,y*.045*(.1+random()), y*.0025, c);
    }
    for (let i=0; i<215; i++) {
      const y=190+409*random(), x=534 + jitter(.106*y)*random();
      stroke(choose(["#ffb778a0","#ffd79f87","#ffbc7b50","#ffd89580"]),.5+random()*2.6,x-8,y,x+10*random(),y);
    }
    for (const west of [true,false]) shore(west);
    path("M444 209Q504 198 562 209",null,"#684a4a",5);
    path("M444 205Q504 194 562 205",null,"#ffb36b",1.4);
    for (let i=0;i<9;i++) {
      const x=456+12*i, y=198+(i-4)**2*.195;
      stroke("#533949",1.3,x,y,x,y+6);
      dot(x,y,1.5,"#ffc870");
    }
    for (let i=0;i<27;i++) {
      const y=185+random()*57;
      leaves(587+random()*110,y,11+random()*11,7+random()*13,i%3===0?moss:cedar,24);
    }
    for (const [x,y,s,p] of [[37,224,1.5,cherry],[233,221,1,cedar],[286,224,.85,cherry],[339,243,.55,moss],
            [401,240,.37,cedar],[676,225,.91,cherry],[785,200,1.18,cedar],[883,203,1.3,cherry],[980,222,1.5,cedar]]) {
      tree(x,y,s,p);
    }
  }
  function lantern(x, y, s, on = true) {
    local(x,y,s);
    if (on) { glow(0,0,45,"#f36d187e"); glow(0,0,21,"#ffad346a"); }
    box(-1,-19,2,35,"#63383a");
    oval(0,0,8,11,on ? "#fd6b2c" : "#623b38",coal,1.6);
    oval(0,0,5.7,10,on ? "#ffbf56" : "#a4563e");
    if (on) oval(-1,0,3.6,8,cream);
    for (let v=-5;v<8;v+=4) stroke("#833b303e",.9,-7,v,7,v);
    for (const y0 of [-12,9]) box(-5.2,y0,10.4,3.3,coal);
    box(-1.4,12,2.8,5,"#e85726");
    finish();
  }
  function windowPane(x,y,w,h,on=true) {
    box(x-4,y-4,w+8,h+9,"#382737");
    box(x,y,w,h,on ? wash(y,y+h,"#e37437","#ffb553","#ffe599") : "#304856");
    if (on) glow(x+w*.5,y+h*.5,w*1.55,"#ff973c4d");
    for (let i=3;i<w;i+=7) box(x+i,y,1.7,h,"#633936");
    for (let j=7;j<h;j+=11) box(x,y+j,w,1.8,"#633936");
    box(x-5,y+h+2,w+10,3,"#ac6840");
  }
  function roof(x,y,w,h,pitch) {
    local(x,y);
    const side = pitch*w;
    // Each course flares a little more than the last. Raised, curved tile lips catch the light.
    function course(q,t) {
      const flare = (t - .5) ** 2;
      return [side*(1-q) + (w-2*side+2*q*side)*t, h * (q - .18 * flare * (q + q*q))];
    }
    const rows = max(4,round(h/9)), cols = max(7,round(w/11));
    const tone = ["#324758","#314958","#263b50","#2e4856","#2c3b4e","#223447"];
    for (let j=0;j<rows;j++) {
      const a=j/rows, b=(j+1)/rows;
      for (let k=0;k<cols;k++) {
        const u=k/cols, v=(k+1)/cols;
        const p=course(b,u), q=course(b,v);
        poly([...course(a,u),...course(a,v),...q,...p],choose(tone),"#203243",1);
        stroke("#7391978a",1.15,...course(a,u),...p);
        stroke(j===0?"#b69578":"#98abb16b",1.15,...p,q[0]-3,q[1]);
      }
    }
    for (const [d,c,lw] of [[4,"#1b2434",10],[-1,"#77524a",3],[-4,"#da955d",1.35]]) {
      const rim=[];
      for (let t=0;t<=20;t++) {
        const p=course(1,t/20); rim.push(p[0],p[1]+d);
      }
      stroke(c,lw,...rim);
    }
    for (const u of [0,1]) {
      stroke("#1d2737",6,...course(0,u),...course(1,u));
      stroke("#dab57e",1.6,...course(0,u),...course(1,u));
    }
    stroke("#192637",7,side-5,0,w-side+5,0);
    stroke("#c1a277",1.75,side-4,-3,w-side+3,-3);
    for (const x0 of [side-5,w-side+5]) dot(x0,-3,4.6,"#1e3041","#be975e",1);
    finish();
  }
  function house(x, y, s, kind) {
    local(x,y,s);
    const bakery=kind==="bakery", mill=kind==="mill", upper=mill || bakery;
    oval(0,-1,121,18,"#17293a7e");
    if (upper) {
      box(-78,-140,157,89,"#8e6149");
      box(-76,-126,151,52,"#d29664");
      for (let i=-70;i<80;i+=35) box(i,-130,6,55,"#5b3e3a");
      for (const u of [-54,-20,16,50]) windowPane(u-10,bakery?-120:-110,21,26,mill || u>0);
      if (bakery) {
        box(35,-222,29,76,"#633a36"); box(36,-222,22,68,"#9a5140");
        for (let j=0; j<7;j++) stroke("#cf8354",1,37,-220+j*9,58,-220+j*9);
        box(31,-223,37,7,coal); box(29,-226,41,4,"#c2825c");
      }
      roof(-108,bakery?-196:-180,216,65,.21);
      if(mill) {
        path("M-55-113L-55-144L0-193L55-144L55-113Z","#9f6649",coal,4);
        for(let i=-5;i<=5;i++) box(9*i-1,-182+abs(i)*8,3,70-abs(i)*8,"#603f36");
        path("M-69-134Q-30-151 0-198Q30-151 69-134",null,"#1b283a",13);
        path("M-69-140Q-30-157 0-203Q30-157 69-140",null,"#ca9963",3);
        dot(0,-146,23,"#ffb854",coal,4);
        glow(0,-146,45,"#ff983d97");
        dot(0,-146,18,"#ffe396","#8b4b36",2);
        for(let i=0;i<10;i++) {
          stroke("#844032",2,0,-146,21*cos(i*TAU/10),-146+21*sin(i*TAU/10));
        }
        dot(0,-146,7,"#ffd87d","#894834",2);
      }
    }
    box(-89,-81,178,81,"#804838");
    box(-86,-69,172,57,"#c78555");
    for (let i=0;i<14;i++) box(-83,-65+i*4,166,1.7,"#914c3867");
    for (const x0 of [-87,-42,0,37,81]) box(x0,-77,7,77,"#613a33");
    box(-92,-9,184,9,coal); box(-92,-12,184,4,"#9e6d52");
    box(-92,-74,184,11,"#533939"); box(-88,-64,177,15,"#2f21384c");
    for (let i=-87;i<89;i+=17) box(i,-71,5,12,"#402c30");
    if(bakery) roof(-112,-87,224,21,.136);
    else roof(-112,mill?-94:-143,224,mill?28:78,.136);
    for (const u of [-58,58]) windowPane(u-17,-51,34,31, !bakery || u>0);
    box(-23,-54,46,49,"#392837");
    box(-18,-49,36,44,"#824534");
    for (let j=-16;j<20;j+=5) box(j,-48,2,42,"#512e2e");
    dot(9,-22,2.6,honey);
    for (let j=0;j<3;j++) box(-28-j*2,-5+j*4,56+j*4,4,["#d7a268","#8e674f","#5b4441"][j]);
    if (bakery || mill) {
      const cloth = bakery ? "#b64632" : "#236068";
      for (const u of [-26,-8,10]) {
        poly([u,-59,u+17,-59,u+16,-32,u,-34],cloth,coal,1);
        stroke("#ecc280",.8,u+2,-36,u+14,-34);
      }
      dot(0,-46,9,null,"#ffe09d",1.8);
      if (bakery) path("M-6-44Q0-54 6-44Q3-41-6-44Z",cream);
      else for (let i=0;i<6;i++) stroke(honey,1.7,0,-46,cos(i*TAU/6)*7,-46+sin(i*TAU/6)*7);
    }
    for (const u of [-76,76]) lantern(u,-49,.82,!bakery || u>0);
    for (const u of [-82,79]) meadow(u,2,.66,true);
    finish();
  }
  function millWheel(sec) {
    local(276,248,.88,1);
    for (const dx of [11,0]) {
      local(dx,0,1,1,sec*.36);
      const wood = dx ? "#422f32" : "#965639";
      for (let i=0;i<16;i++) {
        ctx.rotate(TAU/16);
        if (!dx) {
          box(-3.5,-50,7,14,"#663a33");
          box(-3.5,-48,7,2.4,"#dc9054");
        }
        if (i%2) {
          stroke(coal,7,0,0,0,41);
          stroke(wood,4.2,0,0,0,41);
        }
      }
      dot(0,0,40,null,coal,10);
      dot(0,0,40,null,wood,6);
      if (!dx) {
        dot(0,0,43,null,"#dc9657",1.5);
        for(let i=0;i<16;i++) dot(40*cos(i*TAU/16),40*sin(i*TAU/16),1.45,honey);
      }
      finish();
    }
    dot(0,0,11,"#a76b41",coal,3); dot(0,0,6,ink); dot(-1,-1,2.5,honey);
    finish();
    for(let i=0;i<17;i++) {
      const x=263+i*2.7, t=(sec*1.8+i*.44)%1;
      const y=295-22*t*(1-t);
      stroke("#bce9e7ac",1.4,x,y,x+2+sin(i+t)*3,y+2);
    }
  }
  function millstream() {
    path("M253 278L257 303Q302 310 368 288L393 273L384 253L324 265Z","#2b3842");
    path("M252 286L260 301Q295 307 367 285L392 266L319 275Z",wash(268,309,"#2c5261","#62999b","#4d7780"));
    for(let i=0;i<40;i++) {
      const x=265+random()*77,y=299-(x-264)*.214+random()*5;
      stroke(i%3?"#b3e0da84":"#2c4b60",1.25,x-3,y-3,x+6,y-3);
    }
    stroke("#695046",5,258,304,289,306,323,300,351,291);
    stroke("#c18f5a",1.45,258,302,289,304,323,298,351,289);
    meadow(317,300,.72,true);meadow(248,301,.61);
  }
  function market() {
    local(47,404,.88);
    box(-78,-91,158,89,"#503435");
    for(let j=-65;j<80;j+=26) box(j,-94,11,92,"#2e2730");
    for(let i=-4;i<5;i++) {
      const x=18*i-9;
      const c=i%2 ? "#c44732" : "#e9ba7c";
      poly([x,-117,x+18,-117,x*1.24+22,-76,x*1.24,-76],c,"#7a3f37",1);
      oval(x*1.24+11,-76,11,9,c);
    }
    stroke(coal,5,-88,-118,91,-118);
    box(-84,-38,174,39,"#774036");
    for(let j=-80;j<92;j+=12) box(j,-35,2.8,33,"#492f2c");
    for(let j=-65;j<90;j+=33) {
      for(let i=0;i<15;i++) dot(j+jitter(12),-43-random()*12,4.8,choose(["#c03e21","#f86c22","#819446","#f5a031"]),"#7b3f29");
    }
    box(-90,-42,186,7,"#cd8c52");
    lantern(68,-55,.87);
    finish();
  }

  function bridge() {
    oval(510,351,164,42,"#18243786");
    const arch = "M345 336Q497 280 684 330L684 379L605 374C579 305 444 305 410 374L345 379Z";
    path(arch, wash(307,377,"#8e7165","#4f4c56","#283447"),"#223442",5);
    path("M403 373C432 290 579 290 614 372",null,"#253744",17);
    for (let i=0;i<21;i++) {
      const k=1+(i-10)**2*.002;
      const a=(i+.05)*Math.PI/21, b=(i+.95)*Math.PI/21;
      const pt=(t,r)=>[508+cos(t)*(97+r)*k,378-sin(t)*(56+r)];
      poly([...pt(a,0),...pt(b,0),...pt(b,11),...pt(a,11)],choose(["#886e62","#675d5e","#a17f6a"]));
    }
    const curve=x=>295+(x-510)**2*.00107;
    for (const [dy,width,c] of [[14,25,"#57363a"],[12,21,"#b07953"],[9,15,"#d49a5e"],[23,4,"#ffbc65"]]) {
      const rail=[];
      for (let x=357;x<=663;x+=3) rail.push(x,curve(x)+dy);
      stroke(c,width,...rail);
    }
    for(let x=359;x<665;x+=15.1) {
      const y=curve(x); stroke("#594143",3,x,y-19,x,y+3);
    }
    for(let x=360;x<=660;x+=50) {
      const y=curve(x);
      box(x-4,y-28,8,33,"#392933"); dot(x,y-26,5,"#d28644");
    }
    for (const [dy,lw,c] of [[-17,7,"#442b34"],[-20,3,"#e67542"],[-6,3,"#803a33"]]) {
      const rail=[];
      for(let x=349;x<671;x+=3) rail.push(x,curve(x)+dy);
      stroke(c,lw,...rail);
    }
    for (const x of [410,610]) {
      const y=curve(x);
      stroke(ink,5,x,y,x,y-56);
      stroke(ink,4,x-12,y-56,x+12,y-56);
      lantern(x,y-42,.98);
    }
  }
  function tower() {
    local(362,327,.82);
    for(const u of [-36,29]) {
      box(u,-104,9,106,"#482b2d"); box(u,-102,3,97,"#a85c33");
      box(u-4,-4,17,7,"#242738");
    }
    stroke("#462c31",7,-33,-62,-6,-98,31,-62);
    stroke("#bb6e3a",4,-41,-89,42,-89);
    roof(-61,-136,122,43,.33);
    stroke(ink,3,0,-94,0,-72);
    finish();
  }
  function bell(age) {
    local(362,264,.82,.82,age<5 ? .42*sin(9*age)*Math.exp(-.54*age) : 0);
    dot(0,0,5,"#bf7741",coal,3);
    stroke("#f1b657",3,0,30,0,58);
    dot(0,55,4,honey,coal,2);
    path("M-25 38C-12 32-25 4 0 3C25 4 13 31 25 38L26 42L-26 42Z",wash(4,44,"#ffe191","#d6923f","#ae5a30","#faba49"),coal,3);
    stroke("#ffdf84",2.5,-17,21,17,21);
    stroke("#ffc068",3,-23,39,23,39);
    stroke("#743e2e",2,-20,35,20,35);
    path("M-12 16Q-9 9-5 9",null,cream,3.2); finish();
    for(let i=0;i<3;i++) {
      const f=(age-.38*i)/2.4;
      if(f<0 || f>=1) continue;
      ctx.save();ctx.globalAlpha=.85*(1-f);
      oval(362,285,27+f*75,20+f*47,null,"#ffda74",3.4-2*f);ctx.restore();
    }
  }
  function quay(x,y,west) {
    local(x,y,west?1:-1,1);
    oval(-4,19,84,22,"#10273e93");
    for(const a of [-111,-52,26]) {
      box(a,-12,10,51,"#332730");box(a,-9,3,45,"#754234");
      stroke("#b98b53",2.5,a,20,a+9,20);
    }
    box(-130,14,175,10,"#422b31");
    for(let j=-129;j<36;j+=12) {
      poly([j,-21,j+12,-21,j+20,16,j+8,16], choose(["#c17f4e","#a96a49","#98604b"]),"#744130",1.4);
      stroke("#ffc6779c",1.5,j+1,-20,j+9,14);
      dot(j+13,12,1,coal);
    }
    stroke("#eaa563",2,-120,16,43,16);
    for (const a of [-100,-49,31]) {
      box(a-5,2,10,26,"#482e2d");oval(a,2,5,2,"#b98557");
      stroke("#e8af6b",2,a-5,7,a+5,7);
    }
    stroke(ink,5,-77,-16,-77,-84,-54,-84);
    stroke("#a5643b",2,-79,-20,-79,-84);
    stroke(ink,3,-76,-71,-63,-83);
    lantern(-58,-65,1.16);
    finish();
  }
  function foreground() {
    for (const side of [1,-1]) {
      local(side>0 ? 0:1000,0,side,1);
      for(let i=0;i<12;i++) {
        const x=i*18,y=519+sin(i*.7)*24+i*6;
        leaves(x,y,38,30,i%3===0?moss:shade,30); meadow(x,y-7,1.12,true);
      }
      for(let i=0;i<10;i++) leaves(18*i,582+24*sin(i*.8),51,40,shade,30);
      for(let i=0;i<25;i++) {
        const u=random()*240, v=594-random()*80+u*.17;
        stroke("#213836",2,u,615,u+5,v);
        oval(u+5,v-6,2.3,9,"#cea365",null,1,.21);
        if (i%2===0) meadow(u,v+39,1.8,true);
      }
      for(let i=0;i<8;i++) leaves(39*i,610+sin(i)*15,57,31,shade,34);
      path("M-8 124Q37-5 172 8L149-2L-14-8Z","#132638");
      for(let i=0;i<9;i++) {
        const x=27*i,y=79*Math.exp(-i*.4)+jitter(23)-29;
        leaves(x,y,38,32,shade,54);
      }
      finish();
    }
  }
  function town() {
    landscape();
    house(150,274,1.01,"mill"); house(773,287,1.04,"bakery");
    house(921,367,.92,"cottage");
    millstream();
    for(const [x,y,s] of [[113,310,.9],[142,324,.65],[286,380,.73],[229,422,.92],
            [210,450,1.1],[134,475,.9],[911,468,1],[836,417,1],[792,387,.82],
            [688,296,.6],[863,372,.74],[843,484,.96],[188,501,.62]]) {
      leaves(x,y,24*s,12*s,moss,24);
      meadow(x,y+5,s,true);
    }
    for(const side of [1,-1]) {
      local(side===1?38:949,448,side,1);
      stroke("#44343b",6,2,-13,74,20,118,64);
      stroke("#d39e68",1.7,2,-16,74,17,118,61);
      for(const [x,y] of [[10,0],[47,16],[77,30],[102,54]]) {
        box(x-4,y-25,8,37,"#604133");box(x-3,y-24,2,34,"#b57e51");
        oval(x,y-25,4.5,1.8,"#ddad6d");
      }
      finish();
    }
    bridge(); tower(); market();
    quay(320,450,true);quay(680,450,false);
    for(const [x,y,s,p] of [[7,303,1.23,cedar],[974,413,1.03,cherry],[43,501,.73,cherry]]) tree(x,y,s,p);
    foreground();
  }
  function glitter(sec,light) {
    glow(554,74,72,"#fff5b865");
    dot(554,74,31.8,"#fff4c280");
    for (const [x,y] of [[74,225],[226,225],[410,263],[610,263],[262,385],[738,385],[852,236],[851,322]]) {
      glow(x,y,26,"#ff932753");
      glow(x,y,11,"#ffcf716e");
    }
    for(let i=0;i<72;i++) {
      const y=367+(i*127)%234+1.8*sin(sec+i), a=edge(y,true), b=edge(y,false);
      const x=mix(a+5,b-5,(i*.38196)%1)+4*sin(sec*.74+i*3);
      const r=1+7*(1+sin(sec*1.8+i*5));
      stroke("#c3e6dc66",1.5,x-r,y,x+r,y);
      if(i%6===0) star(514+(i*191)%61,y,(2+sin(3*sec+i)*2),"#ffe2aa");
    }
    if (light) {
      glow(636,425,76,"#ff892a68",1.9);
      for(let i=0;i<48;i++) {
        const x=632+sin(1.3*sec+i*1.5)*(7+i*.9), y=379+i*4.7+3*sin(sec+i);
        stroke(i%2 ? "#ffb33fa3" : "#ffe5a4b0",2,x-6,y,x+7+6*sin(sec+i),y);
      }
      local(773,287,1.04);
      glow(-68,-79,129,"#ff8d2077");
      windowPane(-75,-51,34,31);
      for(const u of [-54,-20]) windowPane(u-10,-120,21,26);
      lantern(-76,-49,.82);
      glow(-62,-39,87,"#ff9e2868");
      finish();
    }
    for(let i=0;i<32;i++) {
      const x=(i*137.065)%1000+6*sin(sec+i), y=319+(i*82)%271+9*cos(.87*sec+i*2);
      const b=.5+.5*sin(sec*1.56+i*5);
      if (x>edge(y,true) && x<edge(y,false)) continue;
      glow(x,y,b*6+2,"#ffdc5e70");dot(x,y,b*1.55,"#fff1a3");
    }
    for(let j=0;j<6;j++) {
      const t=((sec*.13+j/6)%1+1)%1;
      oval(825-42*t+sin(7*t)*6,53-79*t,4+16*t,6+11*t,"#ffeed120");
    }
  }

  // Puppets are in foot-relative coordinates, facing right. The same head
  // artwork goes into the portrait, including all animal-specific markings.
  const fur = new Map([
    ["hare","#fff0cf"], ["fox","#e96c37"], ["cat","#f4b560"],
    ["owl","#688499"], ["bear","#aa6038"]
  ]);
  const dark = "#302332", white = "#fff4d2";
  function ear(x, dir, look, coat, flick) {
    local(x,-8,dir,1,flick);
    if(look==="hare") {
      path("M-6-2C-11-20-9-39-1-39C7-38 11-14 6 0Z",coat,dark,2.4);
      path("M-2-4C-7-27-2-35 0-32Q5-23 3-4Z","#ee9c81");
      path("M-4-28Q-4-34 0-37",null,"#fffed9",1.8);
    } else if(look==="bear") {
      dot(0,-6,8.8,coat,dark,2.6);dot(0,-6,5,"#66382e");
    } else if(look==="owl") {
      path("M-9-6Q3-7 8-15Q10-6 5 4Z",coat,dark,2.3);
    } else {
      path("M-11-5Q2-19 6-19Q9-15 8 8Z",look==="fox"?"#5e3430":coat,dark,2.6);
      path("M-5-5L4-14L5-1Z",look==="fox"?"#e48654":"#df7759");
    }
    finish();
  }
  function head(look, accent, phase, blink, happy, frontal) {
    const coat = fur.get(look) || "#e1ac78";
    const fox=look==="fox", owl=look==="owl", cat=look==="cat", bear=look==="bear", hare=look==="hare";
    const width=hare?18.8:bear?23:21;
    const turn=frontal ? 0 : 3;
    for (const dir of [-1,1]) ear(dir*(hare?8:15),dir,look,coat,hare?.17*sin(phase+dir)+.12:.04);
    if (fox) {
      path("M-20-1C-19-23 16-24 20-1L26 3L22 6L25 8Q8 20 1 18Q-10 18-25 8L-20 6L-26 3Z",coat,dark,2.6);
      path("M-23 4Q-5 2 3 10Q10 2 23 4L19 6L22 8Q-1 25-22 8L-18 6Z",white);
      path("M-7-14Q3-8 1 1Q4-6 10-9L8-15Q2-17-7-14Z","#fd9150");
    } else {
      oval(0,0,width,owl?20:18,coat,dark,2.55);
      path("M-14-10Q-7-17 5-15",null,"#ffebb0ac",2);
    }
    if(owl) {
      for(const d of [-1,1]) {
        oval(d*9,1,10.5,12,white);
        dot(d*9+turn*.6,1,6.6,"#ef9a3f");
        stroke("#354255",2.4,d*13,-13,0,-9);
      }
      poly([turn-4,4,turn+4,4,turn,11],"#ffa92e",dark,1.4);
    } else {
      if(cat) {
        for(const x of [-6,0,6]) pathStripe(x,-15,7,"#a85635");
        path("M-16 7Q-6 7 2 1Q10 8 17 6C16 19-15 20-16 7Z",white);
      }
      if(bear) oval(turn,7,9.8,7.8,"#edb46d");
      if(hare) {
        path("M-14 11Q-9 18 1 16Q12 17 15 9Q6 13-14 11Z","#ead3bb");
        stroke(accent,2.3,-11,-11,-8,-8);stroke(accent,2.3,-8,-13,-5,-9);
      }
      const nose=bear?4.3:fox?3.3:2.8;
      oval(turn,5,nose,nose*.68,hare?"#9e5547":dark);
      local(turn,7);
      if(happy) path("M-4 0Q0 9 4 0Z","#ce634b",dark,1.5);
      else path("M-4 1Q-2 4 0 1Q3 4 4 1",null,dark,1.3);
      finish();
      for(const d of [-1,1]) {
        oval(turn*.46+d*13,5.2,hare?3.4:2.7,1.8,bear?"#ed895d":"#eb8769ad");
        if(cat) {
          stroke(dark,1.1,d*16,4,d*25,2);
          stroke(dark,1.1,d*16,7,d*24,9);
        }
      }
    }
    for(const d of [-1,1]) {
      const x=(owl?9:8.2)*d+turn*(owl?.6:1);
      if(blink || happy) {
        local(x,1);path("M-3 0Q0-4 3 0",null,dark,2.2);finish();
      } else {
        oval(x,.7,owl?4.7:2.55,owl?5.1:3.7,dark);
        dot(x-.75,-.7,owl?1.65:1.05,"#ffffe9");
      }
    }
    if(fox) {
      for(const [x,y] of [[-13,-13],[-10,-15],[-10,-11],[-15,-10]]) dot(x,y,2.6,"#ffe5bc",dark,.7);
      dot(-12,-12,2.1,"#f59445");
    }
  }
  function pathStripe(x,y,h,c) { poly([x-2.3,y,x+2.3,y,x,y+h],c); }
  function tail(look,step) {
    local(-9,-11,1,1,.12*step);
    if(look==="fox") {
      path("M3 5Q-28 12-28-24C-17-13-8-20-3-5Z","#e26635",dark,2.7);
      path("M-27-21Q-21-16-14-16L-20-12L-16-10L-24-7Z",white);
    } else if(look==="cat") {
      const d="M1 5C-17 6-26-4-22-14Q-20-20-15-17";
      path(d,null,dark,9);path(d,null,"#e99342",5);
      stroke("#944430",2.5,-24,-9,-20,-9);
    } else if(look==="hare") dot(-6,1,6.1,white,dark,2);
    finish();
  }
  function puppet(resident,phase,moving,happy,portrait=false,cargo="") {
    const look=resident.look || "cat", accent=resident.color || "#c86143";
    const bear=look==="bear", owl=look==="owl", hare=look==="hare";
    const step=moving ? sin(phase) : 0;
    const lift=moving ? -abs(step)*(hare?5.2:2.8):.85*sin(phase);
    if(!portrait) {
      tail(look,step);
      for(const d of [-1,1]) {
        const stride=d*step*(bear?3:5);
        oval(d*6+stride,-4+min(0,stride),5.7,4,"#633c35",dark,2.3);
      }
    }
    local(0,lift,bear?1.1:1,1);
    path("M-9-25Q-16-16-15-7Q-2-2 15-7Q14-22 9-25Z",accent,dark,2.4);
    path("M-13-10Q2-7 13-10",null,"#7941376b",3.4);
    stroke(white,1.2,0,-17,0,-8);
    for(const y of [-16,-11]) dot(3,y,1.45,dark);
    const coat=fur.get(look)||"#d3916c";
    for(const d of [-1,1]) {
      local(d*11,-19,d,1,-.34*step);
      oval(2,5,4.1,owl?8:5,coat,dark,2.2,.33);
      finish();
    }
    const scarf=hare?"#d54a32":bear?"#476149":owl?"#235167":look==="fox"?"#9e3140":"#24716d";
    path("M-10-25L-24-18L-17-18L-19-12L-5-19Z",scarf,dark,1.6);
    oval(0,-21,15,5.6,scarf,dark,1.6);
    dot(6,-18.5,2.7,honey,dark,1.25);
    if(cargo) {
      local(14,-14);
      if(cargo==="flour") {
        path("M-7 6Q-12 1-3-8L-6-14L6-14L4-8Q13 4 6 6Z","#edd5a0",dark,2.2);
        stroke("#995737",2,-4,-8,5,-8);
      } else if(cargo==="tin") {
        box(-7,-5,14,10,dark);box(-6,-4,12,7,"#3e938e");box(-7,-6,14,2,cream);
        path("M-5-5Q0-15 5-5",null,dark,2);
      } else {
        dot(0,0,6.7,"#ffcc6a",dark,2.1);dot(0,0,3,null,"#b7763d",1.6);
      }
      finish();
    }
    local(0,-39,1,1,.053*step+(happy?-.1:0));
    head(look,accent,phase,!portrait && sin(phase*.59)>.997,happy,portrait);
    finish();finish();
  }

  function skiff(x,y,dir,sec,rowing,front) {
    local(x,y,dir,1);
    if(!front) {
      oval(0,12,97,10,"#10293b91");
      for(let i=0;i<5;i++) {
        const r=1.4*sin(i+sec*3);
        stroke("#aee3d6a3",1.6,-83+r*7,14+i*3,-66+r*10,14+i*3);
        stroke("#eff4d784",1.3,67+r*5,8+i*3,86+r*10,8+i*3);
      }
      path("M-78-12Q-32-19 36-14L81-19L51 7L-55 7Z","#4b3232",ink,3);
      stroke("#d89656",3,-64,-12,61,-12);
      stroke(ink,4,70,-13,70,-64,53,-64);
      lantern(55,-50,.83);
      stroke("#fdd78f",1.55,69,-63,54,-63);
    } else {
      path("M-85-13Q-15 2 83-17Q66 13 44 14L-51 14Q-70 12-85-13Z",wash(-15,15,"#bd6b3f","#924236","#412a38"),ink,3);
      path("M-84-13Q-16 2 82-17",null,"#f59a4a",3);
      path("M-70 0Q-8 10 69-4",null,"#ffc472",1.8);
      for(const a of [-47,-19,9,37]) dot(a,5,2,ink);
      local(-28,-12,1,1,rowing?.45*sin(sec*3):0);
      stroke(ink,6,14,-12,-40,27);stroke("#df9650",3,14,-12,-40,27);
      poly([-25,13,-46,23,-50,30,-43,33,-23,16],"#b26038",ink,2);
      finish();
    }
    finish();
  }

  // Index successful effects, not the final summary: moving a time slider
  // backwards across a failed rule or midnight must restore the same picture.
  function history(project, trace) {
    const saved=histories.get(trace);
    if(saved && saved.project===project) return saved;
    const places=new Map(project.places.map(p=>[p.id,p]));
    const isTown=Object.entries(sites).every(([k,[x,y]])=>places.get(k)?.x===x && places.get(k)?.y===y)
      && places.size===Object.keys(sites).length;
    const coords=new Map();
    let left=Infinity,right=-Infinity,top=Infinity,bottom=-Infinity;
    if(!isTown) for(const p of project.places) {
      left=min(left,p.x);right=max(right,p.x);top=min(top,p.y);bottom=max(bottom,p.y);
    }
    for(const p of project.places) {
      coords.set(p.id,isTown ? [10*p.x,10*p.y] :
        [right===left?500:81+838*(p.x-left)/(right-left),top===bottom?350:203+292*(p.y-top)/(bottom-top)]);
    }
    const people=new Map();
    for(const r of project.residents) {
      const rules=new Map((r.rules||[]).map(rule=>[rule.id,rule]));
      people.set(r.id,{resident:r,rules,actions:[],heard:[],phase:hash(r.id)%100});
    }
    const initial=project.facts?.lantern || 0;
    const light=[{time:-Infinity,value:initial}], bellTimes=[], crossings=[];
    for (const e of trace?.events || []) {
      const actor=people.get(e.who);
      if(!actor) continue;
      actor.actions.push(e);
      if(e.status!=="ok") continue;
      for(const listener of e.heard || []) people.get(listener)?.heard.push(e);
      const fx=actor.rules.get(e.rule)?.effects || [];
      for(const f of fx) {
        if(f.scope==="world" && f.key==="lantern")
          light.push({time:e.time,value:f.set ?? (light[light.length-1].value+f.add)});
        if(f.scope==="say" && f.key==="bell" && e.from==="bell") bellTimes.push(e);
      }
      if(isTown && crossing(e)) crossings.push(e);
    }
    const data={project,isTown,coords,people,light,bellTimes,crossings};
    if(trace) histories.set(trace,data);
    return data;
  }
  function crossing(e) {
    return (e.from==="pier" && e.to==="landing") || (e.from==="landing" && e.to==="pier");
  }
  function atTime(seq,t) {
    let lo=0,hi=seq.length;
    while(lo<hi) {
      const mid=(lo+hi)>>>1;
      if(seq[mid].time<=t) lo=mid+1; else hi=mid;
    }
    return seq[lo-1];
  }
  function boat(data,t,sec) {
    const e=atTime(data.crossings,t);
    const q=e?clamp((t-e.time)/(e.end-e.time)):0;
    const dir=e?.from==="landing" ? -1 : 1;
    const u=dir>0 ? q : 1-q;
    return {x:mix(399,601,u),y:469+1.55*sin(sec*1.9)+5*sin(Math.PI*u),dir,rowing:!!e&&q<1};
  }
  function cast(data,t,sec,ferry,reduced) {
    const actors=[];
    const scale=clamp(2.6/sqrt(data.people.size),.53,1.03);
    for(const actor of data.people.values()) {
      const e=atTime(actor.actions,t), r=actor.resident, heard=atTime(actor.heard,t);
      const from=data.coords.get(e?.from || r.at), to=data.coords.get(e?.to || r.at);
      if(!to || !from) continue;
      const a=e?t-e.time:Infinity, q=e?clamp(a/(e.end-e.time)):0, active=q<1&&!!e;
      const sailing=data.isTown && active && e.status==="ok" && crossing(e);
      const moving=active && !sailing && e.from!==e.to && e.status==="ok";
      let x=mix(from[0],to[0],q),y=mix(from[1],to[1],q);
      const dir=moving ? (from[0]>to[0]?-1:1) : x<510?1:-1;
      const blocked=e?.status==="blocked" && a<2;
      const phase=reduced ? 0 : moving ? actor.phase+a*(r.look==="bear"?3.7:4.9) : actor.phase+sec*1.94;
      const heardNow=heard && t-heard.time<2.6;
      const happy=e?.status==="ok" && a<2 && (e.heard?.length || e.rule==="share-supper");
      let cargo="";
      if(data.isTown && e?.status==="ok") {
        if(r.id==="mara" && !/^(home-|back-to-mill|deliver-flour)/.test(e.rule)) cargo="flour";
        if(r.id==="tess" && /supper|carry-tin/.test(e.rule)) cargo="tin";
        if(r.id==="niko" && /carry-wick|bring-wick|cross-ferry/.test(e.rule)) cargo="wick";
      }
      actors.push({r,x,y,dir,e,sailing,moving,phase,heardNow,blocked,happy,cargo,scale});
    }
    const crew=actors.filter(a=>a.sailing).sort((a,b)=>Number(b.r.look==="owl")-Number(a.r.look==="owl"));
    crew.forEach((p,i)=>{
      p.x=ferry.x+ferry.dir*(crew.length>1?mix(-28,23,i/(crew.length-1)):-8);
      p.y=ferry.y+1;p.dir=ferry.dir;
    });
    // Multiple sprites standing at one anchor fan out. This is screen-space only.
    if(actors.length<72) {
      actors.sort((a,b)=>a.x-b.x || a.y-b.y || a.r.id.localeCompare(b.r.id));
      for(let n=0;n<5;n++) for(let i=0;i<actors.length;i++) {
        const p=actors[i];
        if(p.sailing) continue;
        for(let j=i+1;j<actors.length;j++) {
          const other=actors[j], gap=52*scale-abs(other.x-p.x);
          if(other.sailing || gap<=0 || abs(p.y-other.y)>49*scale) continue;
          const amount=.5*gap*clamp((49*scale-abs(p.y-other.y))/(28*scale));
          const shift=other.x<p.x?-amount:amount;
          p.x=clamp(p.x-shift,26,974);other.x=clamp(other.x+shift,26,974);
        }
      }
    }
    return actors.sort((a,b)=>a.y-b.y);
  }
  function countryside(data) {
    horizon();
    box(0,189,W,411,wash(189,600,"#8f875e","#727b4c","#425f4a","#193c41"));
    for(let i=0;i<820;i++) {
      const x=random()*W,y=189+random()*415;
      oval(x,y,2+random()*18,1+random()*3,choose(["#f8c77745","#2334423b","#959f5c74"]));
      if(i%13===0) meadow(x,y,.51,true);
    }
    const s=clamp(2.05/sqrt(data.coords.size),.12,.66);
    for(const p of [...data.project.places].sort((a,b)=>a.y-b.y)) {
      const [x,y]=data.coords.get(p.id);
      local(x,y-4,s);
      oval(0,0,119,23,"#b99e6980");
      if(data.coords.size>70) {
        box(-38,-57,76,59,"#a76445");
        poly([-51,-42,0,-85,51,-42],ink);
        box(-14,-30,28,30,honey);
      }
      else if(p.kind==="market") {local(-47,-404);market();finish();}
      else if(p.kind==="bell") {local(-362,-327);tower();bell(Infinity);finish();}
      else if(p.kind==="park"||p.kind==="garden") tree(0,-6,1.3,cedar);
      else if(p.kind==="bridge"||p.kind==="pier"||p.kind==="landing") {
        oval(0,10,129,47,"#9a8856");
        oval(0,10,123,44,wash(-35,49,"#3b5f6e","#54888a","#265364"));
        for(let i=0;i<14;i++) {
          const u=jitter(78),v=jitter(28)+10;
          stroke("#ffefab69",1.55,u-10,v,u+10,v);
        }
        if(p.kind==="bridge") {
          local(-357,-230,.7);bridge();finish();
        } else {
          const west=p.kind==="pier";
          local(-320,-450);quay(320,450,west);finish();
        }
      }
      else if(p.kind==="mill") {
        house(-19,0,.82,"mill");
        local(-142,-236,.86);millWheel(0);finish();
      }
      else house(0,0,.9,p.kind||"house");
      finish();
    }
    foreground();
  }
  let paintedTown;
  function background(data) {
    let canvas=data.isTown?paintedTown:scenery.get(data);
    if(canvas) return canvas;
    const target=ctx;
    canvas=document.createElement("canvas");canvas.width=1600;canvas.height=960;
    ctx=canvas.getContext("2d",{alpha:false});ctx.scale(1.6,1.6);style();seed=144;
    if(data.isTown) town(); else countryside(data);
    grain();ctx=target;
    if(data.isTown) paintedTown=canvas;
    else scenery.set(data,canvas);
    return canvas;
  }
  function setup(canvas,portrait) {
    const rect=canvas.getBoundingClientRect(), w=rect.width||canvas.width, h=rect.height||canvas.height;
    const dpr=min(window.devicePixelRatio||1,2,1920/max(1,w),1240/max(1,h));
    const bw=max(1,round(w*dpr)), bh=max(1,round(h*dpr));
    if(canvas.width!==bw) canvas.width=bw;
    if(canvas.height!==bh) canvas.height=bh;
    ctx=canvas.getContext("2d");
    ctx.resetTransform();style();
    if(portrait) ctx.clearRect(0,0,bw,bh);
    ctx.scale(bw/W,bh/H);
    return {w,h,ax:w/W,ay:h/H};
  }
  function portrait(canvas,resident) {
    setup(canvas,true);
    const tall=resident.look==="hare";
    const pointed=resident.look==="fox"||resident.look==="cat"||!resident.look;
    const s=tall?12.1:pointed?13.35:14.35;
    local(500,tall?665:637,s,s*.6);
    puppet(resident,0,false,false,true);
    finish();
  }
  function word(item,ja) {
    const label=item.name||item.id, words=window.Itonami?.words;
    return ja && words && Object.hasOwn(words,label) ? words[label] : label;
  }
  function label(x,y,text,g,active,occupied) {
    ctx.save();
    const font=clamp(12.5/g.ay,15,24), pad=font*.55;
    ctx.font="600 "+font+"px system-ui,sans-serif";ctx.textAlign="center";ctx.textBaseline="middle";
    const chars=Array.from(text.slice(0,64));
    while(chars.length>1 && ctx.measureText(chars.join("")).width>198-pad*2) chars.pop();
    const short=chars.join("")+(chars.join("").length<text.length?"…":"");
    const width=ctx.measureText(short).width+pad*2, height=font*1.65;
    x=clamp(x,width/2+6,W-width/2-6);y=clamp(y,height/2+6,H-height/2-6);
    if(occupied.length<70) {
      for(const delta of [0,1,-1,2,-2]) {
        const v=y+delta*(height+6);
        if(v<height/2+6||v>H-height/2-6) continue;
        if(occupied.every(a=>abs(v-a.y)>height+2 || abs(x-a.x)>(width+a.width)/2+4)) {
          y=v; break;
        }
      }
      occupied.push({x,y,width});
    }
    ctx.beginPath();ctx.roundRect(x-width/2,y-height/2,width,height,height*.45);
    fill(active?"#fff1cb":"#142634e6",active?"#826037":"#f8cf8daa",1.7);
    ctx.fillStyle=active?ink:cream;ctx.fillText(short,x,y+font*.01,width-2*pad);
    ctx.restore();
  }
  function draw(canvas,options) {
    const {project,trace,selected,place,reduced,labels}=options;
    const t=options.time??0,sec=reduced?0:(options.now??t);
    const data=history(project,trace),g=setup(canvas,false);
    const hits={people:[],places:[]};
    ctx.drawImage(background(data),0,0,W,H);
    const ferry=boat(data,t,sec);
    if(data.isTown) {
      const day=t/project.period%1;
      const night=.07+.25*(1-cos(TAU*day))*.5;
      box(0,0,W,H,"rgba(9,20,57,"+night+")");
      millWheel(.1+sec);
      bell(reduced?Infinity:t-(atTime(data.bellTimes,t)?.time??-Infinity));
      glitter(sec,atTime(data.light,t).value>0);
      skiff(ferry.x,ferry.y,ferry.dir,sec,ferry.rowing,false);
    }
    const actors=cast(data,t,sec,ferry,reduced);
    for(const p of actors) {
      const chosen=selected===p.r.id;
      const s=p.scale*clamp(g.ay/g.ax,.84,1);
      local(p.x,p.y,p.dir*s,p.scale);
      oval(0,1,25,6,"#101a29a0");
      if(chosen) {
        glow(0,-28,46,"#ffc84572");
        oval(0,1,30,8,"#ffc53c48",cream,2.3);
      }
      puppet(p.r,p.phase,p.moving,p.happy,false,p.cargo);
      if(p.blocked) {
        dot(-22,-57,10,"#a83a2d",cream,1.75);
        stroke(cream,2.7,-26,-61,-18,-53);stroke(cream,2.7,-26,-53,-18,-61);
      } else if(p.heardNow) {
        star(-25,-55,10,"#ffe45b");star(-35,-47,4,white);
      }
      finish();
      hits.people.push({id:p.r.id,x:p.x*g.ax,y:(p.y-33*p.scale)*g.ay,r:max(16,35*p.scale*g.ay)});
    }
    if(data.isTown) skiff(ferry.x,ferry.y,ferry.dir,sec,ferry.rowing,true);
    const ja=options.lang==="ja" && project.title==="Bellwater", occupied=[];
    const target=actors.find(p=>p.r.id===selected);
    if(target) {
      const h=target.r.look==="hare"?90:70;
      label(target.x,target.y-h*target.scale-20,word(target.r,ja),g,true,occupied);
    }
    for(const item of project.places) {
      const [x,y]=data.coords.get(item.id),active=place===item.id;
      if(active) oval(x,y,48,14,"#ffaa4233",honey,2.5);
      if(labels||active) label(x,y+26,word(item,ja),g,active,occupied);
      const [u,v,r]=data.isTown?landmarks.get(item.id):[x,y-13,48];
      hits.places.push({id:item.id,x:u*g.ax,y:v*g.ay,r:max(16,r*g.ay)});
    }
    return hits;
  }
  window.ItonamiArt=Object.freeze({draw,portrait});
})();

;window.ItonamiScene = JSON.parse("{\"project\":{\"version\":1,\"title\":\"Bellwater\",\"period\":120,\"facts\":{\"flour\":0,\"lantern\":0,\"seats\":1,\"wick\":0},\"places\":[{\"id\":\"mill\",\"name\":\"Watermill\",\"x\":21,\"y\":30,\"kind\":\"mill\"},{\"id\":\"bell\",\"name\":\"Bell Post\",\"x\":34,\"y\":34,\"kind\":\"bell\"},{\"id\":\"pier\",\"name\":\"Mill Quay\",\"x\":32,\"y\":45,\"kind\":\"pier\"},{\"id\":\"landing\",\"name\":\"East Landing\",\"x\":68,\"y\":45,\"kind\":\"landing\"},{\"id\":\"bakery\",\"name\":\"Window Bakery\",\"x\":75,\"y\":31,\"kind\":\"bakery\"},{\"id\":\"house\",\"name\":\"Tess's House\",\"x\":88,\"y\":39,\"kind\":\"house\"},{\"id\":\"market\",\"name\":\"Wick Market\",\"x\":11,\"y\":42,\"kind\":\"market\"},{\"id\":\"bridge\",\"name\":\"Stone Bridge\",\"x\":51,\"y\":31,\"kind\":\"bridge\"}],\"ties\":[{\"from\":\"ivo\",\"to\":\"mara\",\"kind\":\"friend\",\"value\":2},{\"from\":\"mara\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":2},{\"from\":\"tess\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":1}],\"residents\":[{\"id\":\"mara\",\"name\":\"Mara\",\"at\":\"mill\",\"color\":\"#EB9A66\",\"look\":\"hare\",\"memory\":{},\"rules\":[{\"id\":\"pack-flour\",\"verb\":\"pack-flour\",\"priority\":0,\"at\":6,\"until\":120,\"from\":\"mill\",\"duration\":4,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"carry-flour\",\"verb\":\"carry-flour\",\"priority\":0,\"at\":14,\"until\":120,\"from\":\"mill\",\"to\":\"bell\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"ring-bell\",\"verb\":\"ring-bell\",\"priority\":0,\"at\":26,\"until\":43,\"from\":\"bell\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"say\",\"key\":\"bell\",\"set\":1,\"radius\":37}]},{\"id\":\"walk-to-quay\",\"verb\":\"walk-to-quay\",\"priority\":0,\"at\":27,\"until\":43,\"from\":\"bell\",\"to\":\"pier\",\"duration\":5,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"priority\":30,\"at\":32,\"until\":48,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"add\":-1}]},{\"id\":\"back-to-bell\",\"verb\":\"back-to-bell\",\"priority\":0,\"at\":33,\"until\":54,\"from\":\"pier\",\"to\":\"bell\",\"duration\":6,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"take-bridge\",\"verb\":\"take-bridge\",\"priority\":0,\"at\":48,\"until\":65,\"from\":\"bell\",\"to\":\"bridge\",\"duration\":6,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"leave-bridge\",\"verb\":\"leave-bridge\",\"priority\":0,\"at\":59,\"until\":73,\"from\":\"bridge\",\"to\":\"bakery\",\"duration\":10,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"from-landing\",\"verb\":\"from-landing\",\"priority\":0,\"at\":45,\"until\":58,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"deliver-flour\",\"verb\":\"deliver-flour\",\"priority\":0,\"at\":53,\"until\":80,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"flour\",\"set\":1},{\"scope\":\"self\",\"key\":\"deliveries\",\"add\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"home-by-bridge\",\"verb\":\"home-by-bridge\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"bakery\",\"to\":\"bridge\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"home-by-bell\",\"verb\":\"home-by-bell\",\"priority\":0,\"at\":96,\"until\":120,\"from\":\"bridge\",\"to\":\"bell\",\"duration\":9,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"back-to-mill\",\"verb\":\"back-to-mill\",\"priority\":0,\"at\":105,\"until\":120,\"from\":\"bell\",\"to\":\"mill\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]}]},{\"id\":\"ivo\",\"name\":\"Ivo\",\"at\":\"bakery\",\"color\":\"#F9CA76\",\"look\":\"cat\",\"memory\":{},\"rules\":[{\"id\":\"listen-at-landing\",\"verb\":\"listen-at-landing\",\"priority\":0,\"at\":12,\"until\":120,\"from\":\"bakery\",\"to\":\"landing\",\"duration\":10,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"answer-bell\",\"verb\":\"answer-bell\",\"priority\":0,\"at\":23,\"until\":29,\"from\":\"landing\",\"duration\":2,\"when\":[{\"key\":\"bell\",\"op\":\"\\u003e\",\"value\":0},{\"key\":\"friend\",\"op\":\"\\u003e\",\"value\":0,\"target\":\"mara\"}],\"require\":[],\"effects\":[{\"scope\":\"say\",\"key\":\"answer\",\"set\":1,\"radius\":37}]},{\"id\":\"go-back-alone\",\"verb\":\"go-back-alone\",\"priority\":0,\"at\":29,\"until\":30,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":7,\"when\":[{\"key\":\"bell\",\"op\":\"==\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"bring-the-greeting\",\"verb\":\"bring-the-greeting\",\"priority\":0,\"at\":30,\"until\":120,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"light-window\",\"verb\":\"light-window\",\"priority\":0,\"at\":38,\"until\":55,\"from\":\"bakery\",\"duration\":3,\"when\":[{\"key\":\"bell\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":1}]},{\"id\":\"light-late\",\"verb\":\"light-late\",\"priority\":0,\"at\":60,\"until\":80,\"from\":\"bakery\",\"duration\":3,\"when\":[{\"key\":\"bell\",\"op\":\"==\",\"value\":0}],\"require\":[{\"key\":\"wick\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":1}]},{\"id\":\"close-bakery\",\"verb\":\"close-bakery\",\"priority\":0,\"at\":90,\"until\":120,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":0},{\"scope\":\"world\",\"key\":\"flour\",\"set\":0},{\"scope\":\"world\",\"key\":\"wick\",\"set\":0},{\"scope\":\"self\",\"key\":\"bell\",\"set\":0}]}]},{\"id\":\"tess\",\"name\":\"Tess\",\"at\":\"house\",\"color\":\"#ED937E\",\"look\":\"fox\",\"memory\":{},\"rules\":[{\"id\":\"watch-window\",\"verb\":\"watch-window\",\"priority\":0,\"at\":41,\"until\":42,\"from\":\"house\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"lantern\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":1}]},{\"id\":\"bring-supper\",\"verb\":\"bring-supper\",\"priority\":0,\"at\":42,\"until\":62,\"from\":\"house\",\"to\":\"bakery\",\"duration\":10,\"when\":[{\"key\":\"saw_lamp\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"watch-again\",\"verb\":\"watch-again\",\"priority\":0,\"at\":64,\"until\":65,\"from\":\"house\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"lantern\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":1}]},{\"id\":\"bring-late-supper\",\"verb\":\"bring-late-supper\",\"priority\":0,\"at\":65,\"until\":77,\"from\":\"house\",\"to\":\"bakery\",\"duration\":10,\"when\":[{\"key\":\"saw_lamp\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"share-supper\",\"verb\":\"share-supper\",\"priority\":0,\"at\":55,\"until\":81,\"from\":\"bakery\",\"duration\":5,\"when\":[],\"require\":[{\"key\":\"flour\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"shared_suppers\",\"add\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"carry-tin-home\",\"verb\":\"carry-tin-home\",\"priority\":0,\"at\":82,\"until\":120,\"from\":\"bakery\",\"to\":\"house\",\"duration\":15,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":0}]}]},{\"id\":\"oren\",\"name\":\"Oren\",\"at\":\"pier\",\"color\":\"#97C9DD\",\"look\":\"owl\",\"memory\":{},\"rules\":[{\"id\":\"ready-ferry\",\"verb\":\"ready-ferry\",\"priority\":0,\"at\":28,\"until\":120,\"from\":\"pier\",\"duration\":3,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"row-to-landing\",\"priority\":0,\"at\":32,\"until\":120,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"return-ferry\",\"verb\":\"row-to-quay\",\"priority\":0,\"at\":70,\"until\":120,\"from\":\"landing\",\"to\":\"pier\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"moor-ferry\",\"verb\":\"moor-ferry\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"pier\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"==\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"set\":1}]}]},{\"id\":\"niko\",\"name\":\"Niko\",\"at\":\"market\",\"color\":\"#B4CC7B\",\"look\":\"bear\",\"memory\":{},\"rules\":[{\"id\":\"carry-wick\",\"verb\":\"carry-wick\",\"priority\":0,\"at\":27,\"until\":120,\"from\":\"market\",\"to\":\"pier\",\"duration\":5,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"priority\":20,\"at\":32,\"until\":48,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"add\":-1}]},{\"id\":\"walk-wick-home\",\"verb\":\"walk-wick-home\",\"priority\":0,\"at\":36,\"until\":49,\"from\":\"pier\",\"to\":\"market\",\"duration\":7,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"bring-wick-east\",\"verb\":\"bring-wick-east\",\"priority\":0,\"at\":46,\"until\":58,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":7,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"leave-wick\",\"verb\":\"leave-wick\",\"priority\":0,\"at\":53,\"until\":60,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"wick\",\"set\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"start-wick-home\",\"verb\":\"start-wick-home\",\"priority\":0,\"at\":62,\"until\":120,\"from\":\"bakery\",\"to\":\"landing\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"return-ferry\",\"verb\":\"ride-to-quay\",\"priority\":0,\"at\":70,\"until\":120,\"from\":\"landing\",\"to\":\"pier\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"back-to-market\",\"verb\":\"back-to-market\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"pier\",\"to\":\"market\",\"duration\":9,\"when\":[],\"require\":[],\"effects\":[]}]}]},\"trace\":{\"ticks\":120,\"events\":[{\"time\":6,\"who\":\"mara\",\"rule\":\"pack-flour\",\"verb\":\"pack-flour\",\"status\":\"ok\",\"from\":\"mill\",\"to\":\"mill\",\"end\":10,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":12,\"who\":\"ivo\",\"rule\":\"listen-at-landing\",\"verb\":\"listen-at-landing\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"landing\",\"end\":22,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":14,\"who\":\"mara\",\"rule\":\"carry-flour\",\"verb\":\"carry-flour\",\"status\":\"ok\",\"from\":\"mill\",\"to\":\"bell\",\"end\":26,\"reason\":\"ready\",\"heard\":[],\"causes\":[[6,\"mara\",\"pack-flour\"]]},{\"time\":26,\"who\":\"mara\",\"rule\":\"ring-bell\",\"verb\":\"ring-bell\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"bell\",\"end\":27,\"reason\":\"ready\",\"heard\":[\"ivo\",\"niko\",\"oren\"],\"causes\":[[14,\"mara\",\"carry-flour\"]]},{\"time\":27,\"who\":\"ivo\",\"rule\":\"answer-bell\",\"verb\":\"answer-bell\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"landing\",\"end\":29,\"reason\":\"ready\",\"heard\":[\"mara\",\"oren\",\"tess\"],\"causes\":[[12,\"ivo\",\"listen-at-landing\"],[26,\"mara\",\"ring-bell\"]]},{\"time\":27,\"who\":\"mara\",\"rule\":\"walk-to-quay\",\"verb\":\"walk-to-quay\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"pier\",\"end\":32,\"reason\":\"ready\",\"heard\":[],\"causes\":[[26,\"mara\",\"ring-bell\"]]},{\"time\":27,\"who\":\"niko\",\"rule\":\"carry-wick\",\"verb\":\"carry-wick\",\"status\":\"ok\",\"from\":\"market\",\"to\":\"pier\",\"end\":32,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":28,\"who\":\"oren\",\"rule\":\"ready-ferry\",\"verb\":\"ready-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"pier\",\"end\":31,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":30,\"who\":\"ivo\",\"rule\":\"bring-the-greeting\",\"verb\":\"bring-the-greeting\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"bakery\",\"end\":38,\"reason\":\"ready\",\"heard\":[],\"causes\":[[27,\"ivo\",\"answer-bell\"]]},{\"time\":32,\"who\":\"mara\",\"rule\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"landing\",\"end\":44,\"reason\":\"ready\",\"heard\":[],\"causes\":[[27,\"mara\",\"walk-to-quay\"]]},{\"time\":32,\"who\":\"niko\",\"rule\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"status\":\"blocked\",\"from\":\"pier\",\"to\":\"pier\",\"end\":33,\"reason\":\"world seats was 0, expected \\u003e 0\",\"heard\":[],\"causes\":[[27,\"niko\",\"carry-wick\"],[32,\"mara\",\"cross-ferry\"]]},{\"time\":32,\"who\":\"oren\",\"rule\":\"cross-ferry\",\"verb\":\"row-to-landing\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"landing\",\"end\":44,\"reason\":\"ready\",\"heard\":[],\"causes\":[[28,\"oren\",\"ready-ferry\"]]},{\"time\":36,\"who\":\"niko\",\"rule\":\"walk-wick-home\",\"verb\":\"walk-wick-home\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"market\",\"end\":43,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"niko\",\"cross-ferry\"]]},{\"time\":38,\"who\":\"ivo\",\"rule\":\"light-window\",\"verb\":\"light-window\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":41,\"reason\":\"ready\",\"heard\":[],\"causes\":[[26,\"mara\",\"ring-bell\"],[30,\"ivo\",\"bring-the-greeting\"]]},{\"time\":41,\"who\":\"tess\",\"rule\":\"watch-window\",\"verb\":\"watch-window\",\"status\":\"ok\",\"from\":\"house\",\"to\":\"house\",\"end\":42,\"reason\":\"ready\",\"heard\":[],\"causes\":[[38,\"ivo\",\"light-window\"]]},{\"time\":42,\"who\":\"tess\",\"rule\":\"bring-supper\",\"verb\":\"bring-supper\",\"status\":\"ok\",\"from\":\"house\",\"to\":\"bakery\",\"end\":52,\"reason\":\"ready\",\"heard\":[],\"causes\":[[41,\"tess\",\"watch-window\"]]},{\"time\":45,\"who\":\"mara\",\"rule\":\"from-landing\",\"verb\":\"from-landing\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"bakery\",\"end\":53,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"mara\",\"cross-ferry\"]]},{\"time\":53,\"who\":\"mara\",\"rule\":\"deliver-flour\",\"verb\":\"deliver-flour\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":54,\"reason\":\"ready\",\"heard\":[],\"causes\":[[45,\"mara\",\"from-landing\"]]},{\"time\":55,\"who\":\"tess\",\"rule\":\"share-supper\",\"verb\":\"share-supper\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":60,\"reason\":\"ready\",\"heard\":[],\"causes\":[[42,\"tess\",\"bring-supper\"],[53,\"mara\",\"deliver-flour\"]]},{\"time\":70,\"who\":\"oren\",\"rule\":\"return-ferry\",\"verb\":\"row-to-quay\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"pier\",\"end\":82,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"oren\",\"cross-ferry\"]]},{\"time\":82,\"who\":\"tess\",\"rule\":\"carry-tin-home\",\"verb\":\"carry-tin-home\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"house\",\"end\":97,\"reason\":\"ready\",\"heard\":[],\"causes\":[[55,\"tess\",\"share-supper\"]]},{\"time\":84,\"who\":\"mara\",\"rule\":\"home-by-bridge\",\"verb\":\"home-by-bridge\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bridge\",\"end\":96,\"reason\":\"ready\",\"heard\":[],\"causes\":[[53,\"mara\",\"deliver-flour\"]]},{\"time\":84,\"who\":\"oren\",\"rule\":\"moor-ferry\",\"verb\":\"moor-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"pier\",\"end\":85,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"mara\",\"cross-ferry\"],[70,\"oren\",\"return-ferry\"]]},{\"time\":90,\"who\":\"ivo\",\"rule\":\"close-bakery\",\"verb\":\"close-bakery\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":91,\"reason\":\"ready\",\"heard\":[],\"causes\":[[38,\"ivo\",\"light-window\"]]},{\"time\":96,\"who\":\"mara\",\"rule\":\"home-by-bell\",\"verb\":\"home-by-bell\",\"status\":\"ok\",\"from\":\"bridge\",\"to\":\"bell\",\"end\":105,\"reason\":\"ready\",\"heard\":[],\"causes\":[[84,\"mara\",\"home-by-bridge\"]]},{\"time\":105,\"who\":\"mara\",\"rule\":\"back-to-mill\",\"verb\":\"back-to-mill\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"mill\",\"end\":113,\"reason\":\"ready\",\"heard\":[],\"causes\":[[96,\"mara\",\"home-by-bell\"]]}],\"facts\":{\"flour\":0,\"lantern\":0,\"seats\":1,\"wick\":0},\"ties\":[{\"from\":\"ivo\",\"to\":\"mara\",\"kind\":\"friend\",\"value\":2},{\"from\":\"mara\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":3},{\"from\":\"tess\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":2}],\"residents\":[{\"id\":\"ivo\",\"at\":\"bakery\",\"free\":91,\"memory\":{\"bell\":0}},{\"id\":\"mara\",\"at\":\"mill\",\"free\":113,\"memory\":{\"answer\":1,\"deliveries\":1}},{\"id\":\"niko\",\"at\":\"market\",\"free\":43,\"memory\":{\"bell\":1}},{\"id\":\"oren\",\"at\":\"pier\",\"free\":85,\"memory\":{\"answer\":1,\"bell\":1}},{\"id\":\"tess\",\"at\":\"house\",\"free\":97,\"memory\":{\"answer\":1,\"saw_lamp\":0,\"shared_suppers\":1}}]},\"alternate\":{\"version\":1,\"title\":\"Bellwater\",\"period\":120,\"facts\":{\"flour\":0,\"lantern\":0,\"seats\":1,\"wick\":0},\"places\":[{\"id\":\"mill\",\"name\":\"Watermill\",\"x\":21,\"y\":30,\"kind\":\"mill\"},{\"id\":\"bell\",\"name\":\"Bell Post\",\"x\":34,\"y\":34,\"kind\":\"bell\"},{\"id\":\"pier\",\"name\":\"Mill Quay\",\"x\":32,\"y\":45,\"kind\":\"pier\"},{\"id\":\"landing\",\"name\":\"East Landing\",\"x\":68,\"y\":45,\"kind\":\"landing\"},{\"id\":\"bakery\",\"name\":\"Window Bakery\",\"x\":75,\"y\":31,\"kind\":\"bakery\"},{\"id\":\"house\",\"name\":\"Tess's House\",\"x\":88,\"y\":39,\"kind\":\"house\"},{\"id\":\"market\",\"name\":\"Wick Market\",\"x\":11,\"y\":42,\"kind\":\"market\"},{\"id\":\"bridge\",\"name\":\"Stone Bridge\",\"x\":51,\"y\":31,\"kind\":\"bridge\"}],\"ties\":[{\"from\":\"ivo\",\"to\":\"mara\",\"kind\":\"friend\",\"value\":2},{\"from\":\"mara\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":2},{\"from\":\"tess\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":1}],\"residents\":[{\"id\":\"mara\",\"name\":\"Mara\",\"at\":\"mill\",\"color\":\"#EB9A66\",\"look\":\"hare\",\"memory\":{},\"rules\":[{\"id\":\"pack-flour\",\"verb\":\"pack-flour\",\"priority\":0,\"at\":6,\"until\":120,\"from\":\"mill\",\"duration\":4,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"carry-flour\",\"verb\":\"carry-flour\",\"priority\":0,\"at\":14,\"until\":120,\"from\":\"mill\",\"to\":\"bell\",\"duration\":26,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"ring-bell\",\"verb\":\"ring-bell\",\"priority\":0,\"at\":26,\"until\":43,\"from\":\"bell\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"say\",\"key\":\"bell\",\"set\":1,\"radius\":37}]},{\"id\":\"walk-to-quay\",\"verb\":\"walk-to-quay\",\"priority\":0,\"at\":27,\"until\":43,\"from\":\"bell\",\"to\":\"pier\",\"duration\":5,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"priority\":30,\"at\":32,\"until\":48,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"add\":-1}]},{\"id\":\"back-to-bell\",\"verb\":\"back-to-bell\",\"priority\":0,\"at\":33,\"until\":54,\"from\":\"pier\",\"to\":\"bell\",\"duration\":6,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"take-bridge\",\"verb\":\"take-bridge\",\"priority\":0,\"at\":48,\"until\":65,\"from\":\"bell\",\"to\":\"bridge\",\"duration\":6,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"leave-bridge\",\"verb\":\"leave-bridge\",\"priority\":0,\"at\":59,\"until\":73,\"from\":\"bridge\",\"to\":\"bakery\",\"duration\":10,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"from-landing\",\"verb\":\"from-landing\",\"priority\":0,\"at\":45,\"until\":58,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"deliver-flour\",\"verb\":\"deliver-flour\",\"priority\":0,\"at\":53,\"until\":80,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"flour\",\"set\":1},{\"scope\":\"self\",\"key\":\"deliveries\",\"add\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"home-by-bridge\",\"verb\":\"home-by-bridge\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"bakery\",\"to\":\"bridge\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"home-by-bell\",\"verb\":\"home-by-bell\",\"priority\":0,\"at\":96,\"until\":120,\"from\":\"bridge\",\"to\":\"bell\",\"duration\":9,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"back-to-mill\",\"verb\":\"back-to-mill\",\"priority\":0,\"at\":105,\"until\":120,\"from\":\"bell\",\"to\":\"mill\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]}]},{\"id\":\"ivo\",\"name\":\"Ivo\",\"at\":\"bakery\",\"color\":\"#F9CA76\",\"look\":\"cat\",\"memory\":{},\"rules\":[{\"id\":\"listen-at-landing\",\"verb\":\"listen-at-landing\",\"priority\":0,\"at\":12,\"until\":120,\"from\":\"bakery\",\"to\":\"landing\",\"duration\":10,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"answer-bell\",\"verb\":\"answer-bell\",\"priority\":0,\"at\":23,\"until\":29,\"from\":\"landing\",\"duration\":2,\"when\":[{\"key\":\"bell\",\"op\":\"\\u003e\",\"value\":0},{\"key\":\"friend\",\"op\":\"\\u003e\",\"value\":0,\"target\":\"mara\"}],\"require\":[],\"effects\":[{\"scope\":\"say\",\"key\":\"answer\",\"set\":1,\"radius\":37}]},{\"id\":\"go-back-alone\",\"verb\":\"go-back-alone\",\"priority\":0,\"at\":29,\"until\":30,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":7,\"when\":[{\"key\":\"bell\",\"op\":\"==\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"bring-the-greeting\",\"verb\":\"bring-the-greeting\",\"priority\":0,\"at\":30,\"until\":120,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"light-window\",\"verb\":\"light-window\",\"priority\":0,\"at\":38,\"until\":55,\"from\":\"bakery\",\"duration\":3,\"when\":[{\"key\":\"bell\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":1}]},{\"id\":\"light-late\",\"verb\":\"light-late\",\"priority\":0,\"at\":60,\"until\":80,\"from\":\"bakery\",\"duration\":3,\"when\":[{\"key\":\"bell\",\"op\":\"==\",\"value\":0}],\"require\":[{\"key\":\"wick\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":1}]},{\"id\":\"close-bakery\",\"verb\":\"close-bakery\",\"priority\":0,\"at\":90,\"until\":120,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"lantern\",\"set\":0},{\"scope\":\"world\",\"key\":\"flour\",\"set\":0},{\"scope\":\"world\",\"key\":\"wick\",\"set\":0},{\"scope\":\"self\",\"key\":\"bell\",\"set\":0}]}]},{\"id\":\"tess\",\"name\":\"Tess\",\"at\":\"house\",\"color\":\"#ED937E\",\"look\":\"fox\",\"memory\":{},\"rules\":[{\"id\":\"watch-window\",\"verb\":\"watch-window\",\"priority\":0,\"at\":41,\"until\":42,\"from\":\"house\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"lantern\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":1}]},{\"id\":\"bring-supper\",\"verb\":\"bring-supper\",\"priority\":0,\"at\":42,\"until\":62,\"from\":\"house\",\"to\":\"bakery\",\"duration\":10,\"when\":[{\"key\":\"saw_lamp\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"watch-again\",\"verb\":\"watch-again\",\"priority\":0,\"at\":64,\"until\":65,\"from\":\"house\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"lantern\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":1}]},{\"id\":\"bring-late-supper\",\"verb\":\"bring-late-supper\",\"priority\":0,\"at\":65,\"until\":77,\"from\":\"house\",\"to\":\"bakery\",\"duration\":10,\"when\":[{\"key\":\"saw_lamp\",\"op\":\"\\u003e\",\"value\":0}],\"require\":[],\"effects\":[]},{\"id\":\"share-supper\",\"verb\":\"share-supper\",\"priority\":0,\"at\":55,\"until\":81,\"from\":\"bakery\",\"duration\":5,\"when\":[],\"require\":[{\"key\":\"flour\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"self\",\"key\":\"shared_suppers\",\"add\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"carry-tin-home\",\"verb\":\"carry-tin-home\",\"priority\":0,\"at\":82,\"until\":120,\"from\":\"bakery\",\"to\":\"house\",\"duration\":15,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"self\",\"key\":\"saw_lamp\",\"set\":0}]}]},{\"id\":\"oren\",\"name\":\"Oren\",\"at\":\"pier\",\"color\":\"#97C9DD\",\"look\":\"owl\",\"memory\":{},\"rules\":[{\"id\":\"ready-ferry\",\"verb\":\"ready-ferry\",\"priority\":0,\"at\":28,\"until\":120,\"from\":\"pier\",\"duration\":3,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"row-to-landing\",\"priority\":0,\"at\":32,\"until\":120,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"return-ferry\",\"verb\":\"row-to-quay\",\"priority\":0,\"at\":70,\"until\":120,\"from\":\"landing\",\"to\":\"pier\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"moor-ferry\",\"verb\":\"moor-ferry\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"pier\",\"duration\":1,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"==\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"set\":1}]}]},{\"id\":\"niko\",\"name\":\"Niko\",\"at\":\"market\",\"color\":\"#B4CC7B\",\"look\":\"bear\",\"memory\":{},\"rules\":[{\"id\":\"carry-wick\",\"verb\":\"carry-wick\",\"priority\":0,\"at\":27,\"until\":120,\"from\":\"market\",\"to\":\"pier\",\"duration\":5,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"priority\":20,\"at\":32,\"until\":48,\"from\":\"pier\",\"to\":\"landing\",\"duration\":12,\"when\":[],\"require\":[{\"key\":\"seats\",\"op\":\"\\u003e\",\"value\":0}],\"effects\":[{\"scope\":\"world\",\"key\":\"seats\",\"add\":-1}]},{\"id\":\"walk-wick-home\",\"verb\":\"walk-wick-home\",\"priority\":0,\"at\":36,\"until\":49,\"from\":\"pier\",\"to\":\"market\",\"duration\":7,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"bring-wick-east\",\"verb\":\"bring-wick-east\",\"priority\":0,\"at\":46,\"until\":58,\"from\":\"landing\",\"to\":\"bakery\",\"duration\":7,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"leave-wick\",\"verb\":\"leave-wick\",\"priority\":0,\"at\":53,\"until\":60,\"from\":\"bakery\",\"duration\":1,\"when\":[],\"require\":[],\"effects\":[{\"scope\":\"world\",\"key\":\"wick\",\"set\":1},{\"scope\":\"tie\",\"key\":\"friend\",\"target\":\"ivo\",\"add\":1}]},{\"id\":\"start-wick-home\",\"verb\":\"start-wick-home\",\"priority\":0,\"at\":62,\"until\":120,\"from\":\"bakery\",\"to\":\"landing\",\"duration\":8,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"return-ferry\",\"verb\":\"ride-to-quay\",\"priority\":0,\"at\":70,\"until\":120,\"from\":\"landing\",\"to\":\"pier\",\"duration\":12,\"when\":[],\"require\":[],\"effects\":[]},{\"id\":\"back-to-market\",\"verb\":\"back-to-market\",\"priority\":0,\"at\":84,\"until\":120,\"from\":\"pier\",\"to\":\"market\",\"duration\":9,\"when\":[],\"require\":[],\"effects\":[]}]}]},\"comparison\":{\"ticks\":120,\"events\":[{\"time\":6,\"who\":\"mara\",\"rule\":\"pack-flour\",\"verb\":\"pack-flour\",\"status\":\"ok\",\"from\":\"mill\",\"to\":\"mill\",\"end\":10,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":12,\"who\":\"ivo\",\"rule\":\"listen-at-landing\",\"verb\":\"listen-at-landing\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"landing\",\"end\":22,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":14,\"who\":\"mara\",\"rule\":\"carry-flour\",\"verb\":\"carry-flour\",\"status\":\"ok\",\"from\":\"mill\",\"to\":\"bell\",\"end\":40,\"reason\":\"ready\",\"heard\":[],\"causes\":[[6,\"mara\",\"pack-flour\"]]},{\"time\":27,\"who\":\"niko\",\"rule\":\"carry-wick\",\"verb\":\"carry-wick\",\"status\":\"ok\",\"from\":\"market\",\"to\":\"pier\",\"end\":32,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":28,\"who\":\"oren\",\"rule\":\"ready-ferry\",\"verb\":\"ready-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"pier\",\"end\":31,\"reason\":\"ready\",\"heard\":[],\"causes\":[]},{\"time\":29,\"who\":\"ivo\",\"rule\":\"go-back-alone\",\"verb\":\"go-back-alone\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"bakery\",\"end\":36,\"reason\":\"ready\",\"heard\":[],\"causes\":[[12,\"ivo\",\"listen-at-landing\"]]},{\"time\":32,\"who\":\"niko\",\"rule\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"landing\",\"end\":44,\"reason\":\"ready\",\"heard\":[],\"causes\":[[27,\"niko\",\"carry-wick\"]]},{\"time\":32,\"who\":\"oren\",\"rule\":\"cross-ferry\",\"verb\":\"row-to-landing\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"landing\",\"end\":44,\"reason\":\"ready\",\"heard\":[],\"causes\":[[28,\"oren\",\"ready-ferry\"]]},{\"time\":40,\"who\":\"mara\",\"rule\":\"ring-bell\",\"verb\":\"ring-bell\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"bell\",\"end\":41,\"reason\":\"ready\",\"heard\":[\"niko\",\"oren\"],\"causes\":[[14,\"mara\",\"carry-flour\"]]},{\"time\":41,\"who\":\"mara\",\"rule\":\"walk-to-quay\",\"verb\":\"walk-to-quay\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"pier\",\"end\":46,\"reason\":\"ready\",\"heard\":[],\"causes\":[[40,\"mara\",\"ring-bell\"]]},{\"time\":41,\"who\":\"tess\",\"rule\":\"watch-window\",\"verb\":\"watch-window\",\"status\":\"blocked\",\"from\":\"house\",\"to\":\"house\",\"end\":42,\"reason\":\"world lantern was 0, expected \\u003e 0\",\"heard\":[],\"causes\":[]},{\"time\":46,\"who\":\"mara\",\"rule\":\"cross-ferry\",\"verb\":\"cross-ferry\",\"status\":\"blocked\",\"from\":\"pier\",\"to\":\"pier\",\"end\":47,\"reason\":\"world seats was 0, expected \\u003e 0\",\"heard\":[],\"causes\":[[32,\"niko\",\"cross-ferry\"],[41,\"mara\",\"walk-to-quay\"]]},{\"time\":46,\"who\":\"niko\",\"rule\":\"bring-wick-east\",\"verb\":\"bring-wick-east\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"bakery\",\"end\":53,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"niko\",\"cross-ferry\"]]},{\"time\":47,\"who\":\"mara\",\"rule\":\"back-to-bell\",\"verb\":\"back-to-bell\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"bell\",\"end\":53,\"reason\":\"ready\",\"heard\":[],\"causes\":[[46,\"mara\",\"cross-ferry\"]]},{\"time\":53,\"who\":\"mara\",\"rule\":\"take-bridge\",\"verb\":\"take-bridge\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"bridge\",\"end\":59,\"reason\":\"ready\",\"heard\":[],\"causes\":[[47,\"mara\",\"back-to-bell\"]]},{\"time\":53,\"who\":\"niko\",\"rule\":\"leave-wick\",\"verb\":\"leave-wick\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":54,\"reason\":\"ready\",\"heard\":[],\"causes\":[[46,\"niko\",\"bring-wick-east\"]]},{\"time\":59,\"who\":\"mara\",\"rule\":\"leave-bridge\",\"verb\":\"leave-bridge\",\"status\":\"ok\",\"from\":\"bridge\",\"to\":\"bakery\",\"end\":69,\"reason\":\"ready\",\"heard\":[],\"causes\":[[53,\"mara\",\"take-bridge\"]]},{\"time\":60,\"who\":\"ivo\",\"rule\":\"light-late\",\"verb\":\"light-late\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":63,\"reason\":\"ready\",\"heard\":[],\"causes\":[[29,\"ivo\",\"go-back-alone\"],[53,\"niko\",\"leave-wick\"]]},{\"time\":62,\"who\":\"niko\",\"rule\":\"start-wick-home\",\"verb\":\"start-wick-home\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"landing\",\"end\":70,\"reason\":\"ready\",\"heard\":[],\"causes\":[[53,\"niko\",\"leave-wick\"]]},{\"time\":64,\"who\":\"tess\",\"rule\":\"watch-again\",\"verb\":\"watch-again\",\"status\":\"ok\",\"from\":\"house\",\"to\":\"house\",\"end\":65,\"reason\":\"ready\",\"heard\":[],\"causes\":[[41,\"tess\",\"watch-window\"],[60,\"ivo\",\"light-late\"]]},{\"time\":65,\"who\":\"tess\",\"rule\":\"bring-late-supper\",\"verb\":\"bring-late-supper\",\"status\":\"ok\",\"from\":\"house\",\"to\":\"bakery\",\"end\":75,\"reason\":\"ready\",\"heard\":[],\"causes\":[[64,\"tess\",\"watch-again\"]]},{\"time\":69,\"who\":\"mara\",\"rule\":\"deliver-flour\",\"verb\":\"deliver-flour\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":70,\"reason\":\"ready\",\"heard\":[],\"causes\":[[59,\"mara\",\"leave-bridge\"]]},{\"time\":70,\"who\":\"niko\",\"rule\":\"return-ferry\",\"verb\":\"ride-to-quay\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"pier\",\"end\":82,\"reason\":\"ready\",\"heard\":[],\"causes\":[[62,\"niko\",\"start-wick-home\"]]},{\"time\":70,\"who\":\"oren\",\"rule\":\"return-ferry\",\"verb\":\"row-to-quay\",\"status\":\"ok\",\"from\":\"landing\",\"to\":\"pier\",\"end\":82,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"oren\",\"cross-ferry\"]]},{\"time\":75,\"who\":\"tess\",\"rule\":\"share-supper\",\"verb\":\"share-supper\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":80,\"reason\":\"ready\",\"heard\":[],\"causes\":[[65,\"tess\",\"bring-late-supper\"],[69,\"mara\",\"deliver-flour\"]]},{\"time\":82,\"who\":\"tess\",\"rule\":\"carry-tin-home\",\"verb\":\"carry-tin-home\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"house\",\"end\":97,\"reason\":\"ready\",\"heard\":[],\"causes\":[[75,\"tess\",\"share-supper\"]]},{\"time\":84,\"who\":\"mara\",\"rule\":\"home-by-bridge\",\"verb\":\"home-by-bridge\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bridge\",\"end\":96,\"reason\":\"ready\",\"heard\":[],\"causes\":[[69,\"mara\",\"deliver-flour\"]]},{\"time\":84,\"who\":\"niko\",\"rule\":\"back-to-market\",\"verb\":\"back-to-market\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"market\",\"end\":93,\"reason\":\"ready\",\"heard\":[],\"causes\":[[70,\"niko\",\"return-ferry\"]]},{\"time\":84,\"who\":\"oren\",\"rule\":\"moor-ferry\",\"verb\":\"moor-ferry\",\"status\":\"ok\",\"from\":\"pier\",\"to\":\"pier\",\"end\":85,\"reason\":\"ready\",\"heard\":[],\"causes\":[[32,\"niko\",\"cross-ferry\"],[70,\"oren\",\"return-ferry\"]]},{\"time\":90,\"who\":\"ivo\",\"rule\":\"close-bakery\",\"verb\":\"close-bakery\",\"status\":\"ok\",\"from\":\"bakery\",\"to\":\"bakery\",\"end\":91,\"reason\":\"ready\",\"heard\":[],\"causes\":[[60,\"ivo\",\"light-late\"]]},{\"time\":96,\"who\":\"mara\",\"rule\":\"home-by-bell\",\"verb\":\"home-by-bell\",\"status\":\"ok\",\"from\":\"bridge\",\"to\":\"bell\",\"end\":105,\"reason\":\"ready\",\"heard\":[],\"causes\":[[84,\"mara\",\"home-by-bridge\"]]},{\"time\":105,\"who\":\"mara\",\"rule\":\"back-to-mill\",\"verb\":\"back-to-mill\",\"status\":\"ok\",\"from\":\"bell\",\"to\":\"mill\",\"end\":113,\"reason\":\"ready\",\"heard\":[],\"causes\":[[96,\"mara\",\"home-by-bell\"]]}],\"facts\":{\"flour\":0,\"lantern\":0,\"seats\":1,\"wick\":0},\"ties\":[{\"from\":\"ivo\",\"to\":\"mara\",\"kind\":\"friend\",\"value\":2},{\"from\":\"mara\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":3},{\"from\":\"niko\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":1},{\"from\":\"tess\",\"to\":\"ivo\",\"kind\":\"friend\",\"value\":2}],\"residents\":[{\"id\":\"ivo\",\"at\":\"bakery\",\"free\":91,\"memory\":{\"bell\":0}},{\"id\":\"mara\",\"at\":\"mill\",\"free\":113,\"memory\":{\"deliveries\":1}},{\"id\":\"niko\",\"at\":\"market\",\"free\":93,\"memory\":{\"bell\":1}},{\"id\":\"oren\",\"at\":\"pier\",\"free\":85,\"memory\":{\"bell\":1}},{\"id\":\"tess\",\"at\":\"house\",\"free\":97,\"memory\":{\"saw_lamp\":0,\"shared_suppers\":1}}]}}");
