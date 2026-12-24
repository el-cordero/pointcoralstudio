// Photo editor. Two stacked canvases: the photo, which
// can be brightened without changing the file, and the points and outlines on
// top of it. The browser draws every change at once and tells R to save it.
(function () {
  'use strict';
  var S = null, YELLOW = '#f5c93a';

  function el(id) { return document.getElementById(id); }
  function on(id) { var x = el(id); return !!(x && x.checked); }
  function esc(t) { return String(t == null ? '' : t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function say(text) { Shiny.setInputValue('pc_say', { text: text, nonce: Math.random() }, { priority: 'event' }); }
  function send(type, data) {
    var m = Object.assign({ type: type, nonce: Math.random() }, data || {});
    Shiny.setInputValue('pc_event', m, { priority: 'event' });
  }

  // Geometry ----------------------------------------------------------------
  function dist(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }
  function area(p) { var s = 0, i, q; for (i = 0; i < p.length; i++) { q = p[(i + 1) % p.length]; s += p[i].x * q.y - q.x * p[i].y; } return Math.abs(s) / 2; }
  function len(p) { var s = 0, i; for (i = 1; i < p.length; i++) s += dist(p[i], p[i - 1]); return s; }
  function inside(p, x, y) { var c = false, i, j; for (i = 0, j = p.length - 1; i < p.length; j = i++) if ((p[i].y > y) !== (p[j].y > y) && x < (p[j].x - p[i].x) * (y - p[i].y) / (p[j].y - p[i].y) + p[i].x) c = !c; return c; }
  function onEdge(a, b, x, y) { var dx = b.x - a.x, dy = b.y - a.y, l = dx * dx + dy * dy, t = l ? Math.max(0, Math.min(1, ((x - a.x) * dx + (y - a.y) * dy) / l)) : 0, q = { x: a.x + t * dx, y: a.y + t * dy }; q.d = Math.hypot(q.x - x, q.y - y); q.t = t; return q; }

  function Editor(box) {
    this.box = box;
    this.photo = box.querySelector('.pc-photo');
    this.top = box.querySelector('.pc-top');
    this.points = []; this.sel = new Set(); this.colors = {};
    this.mode = 'select'; this.path = []; this.shapes = [];
    this.cur = null; this.verts = new Set(); this.ruler = null;
    this.show = 'all'; this.hideLabels = false; this.hideShapes = false; this.z = 1; this.ox = 0; this.oy = 0;
    this.img = null; this.id = null; this.scale = null; this.drag = null;
    var self = this;
    new ResizeObserver(function () { self.resize(); }).observe(box);
    this.top.addEventListener('wheel', function (e) { e.preventDefault(); self.zoomAt(e.offsetX, e.offsetY, Math.exp(-e.deltaY * 0.0015)); }, { passive: false });
    this.top.addEventListener('pointerdown', function (e) { self.down(e); });
    this.top.addEventListener('pointermove', function (e) { self.move(e); });
    this.top.addEventListener('pointerup', function (e) { self.up(e); });
    this.top.addEventListener('pointerleave', function () { if (!self.drag) { self.cursor = null; self.hover = null; self.draw(); } });
    this.top.addEventListener('dblclick', function (e) { e.preventDefault(); if (self.path.length) self.finishPath(); });
    this.top.addEventListener('contextmenu', function (e) {
      e.preventDefault();
      if (self.path.length) { self.finishPath(); return; }
      var v = self.hitVertex(e.offsetX, e.offsetY); if (v >= 0) { self.verts = new Set([v]); self.dropVerts(); }
    });
    document.addEventListener('keydown', function (e) { self.key(e); });
  }
  var P = Editor.prototype;

  P.resize = function () {
    var r = window.devicePixelRatio || 1, w = this.box.clientWidth, h = this.box.clientHeight;
    if (!w || !h) return;
    var fresh = !this.w;
    this.w = w; this.h = h; this.r = r;
    [this.photo, this.top].forEach(function (c) { c.width = w * r; c.height = h * r; });
    if (fresh || this.fitted) this.fit(); else this.draw();
  };
  // The part of the view that no tool covers. The photo is fitted into it.
  P.clear = function () { return { l: 74, r: this.w - 8, t: 50, b: this.h - 46 }; };
  P.fitZoom = function () { var c = this.clear(); return Math.min((c.r - c.l) / this.iw, (c.b - c.t) / this.ih); };
  P.fit = function () {
    if (!this.img || !this.w) return;
    this.z = this.fitZoom();
    var c = this.clear(); this.ox = (c.l + c.r - this.iw * this.z) / 2; this.oy = (c.t + c.b - this.ih * this.z) / 2;
    this.fitted = true; this.draw();
  };
  P.zoomAt = function (x, y, k) {
    if (!this.img) return;
    var z = Math.max(this.fitZoom() * 0.8, Math.min(24, this.z * k));
    k = z / this.z; this.ox = x - (x - this.ox) * k; this.oy = y - (y - this.oy) * k; this.z = z;
    this.fitted = false; this.draw();
  };
  // Bring a place to the middle without pulling the edge of the photo into view.
  P.center = function (p, z) {
    if (z) this.z = z;
    var c = this.clear(), hold = function (at, size, a, b) { return size <= b - a ? (a + b - size) / 2 : Math.min(a, Math.max(b - size, (a + b) / 2 - at)); };
    this.ox = hold((p.x + 0.5) * this.z, this.iw * this.z, c.l, c.r);
    this.oy = hold((p.y + 0.5) * this.z, this.ih * this.z, c.t, c.b);
    this.fitted = this.iw * this.z <= c.r - c.l + 1 && this.ih * this.z <= c.b - c.t + 1; this.draw();
  };
  P.toImg = function (x, y) { return { x: Math.max(0, Math.min(this.iw, (x - this.ox) / this.z)), y: Math.max(0, Math.min(this.ih, (y - this.oy) / this.z)) }; };
  // Points sit in the middle of their pixel. Corners of outlines are exact.
  P.toScr = function (p) { return { x: this.ox + (p.x + 0.5) * this.z, y: this.oy + (p.y + 0.5) * this.z }; };
  P.corner = function (p) { return { x: this.ox + p.x * this.z, y: this.oy + p.y * this.z }; };
  P.drawing = function () { return ['scale', 'length', 'area'].indexOf(this.mode) >= 0; };
  P.shape = function () { var c = this.cur; return this.mode === 'scale' ? this.ruler : this.shapes.find(function (q) { return q.id === c; }) || null; };

  // Size in words. Without a scale, areas are a share of the photo.
  P.size = function (kind, pts) {
    var k = this.scale, v;
    if (kind === 'area') {
      v = area(pts);
      return k ? (v / k / k).toFixed(v / k / k < 100 ? 1 : 0) + ' cm\u00b2' : (100 * v / (this.iw * this.ih)).toFixed(1) + '% of photo';
    }
    v = len(pts);
    return k ? (v / k).toFixed(1) + ' cm' : Math.round(v) + ' pixels';
  };

  P.draw = function () {
    var self = this;
    if (this.queued) return; this.queued = true;
    requestAnimationFrame(function () { self.queued = false; self.paint(); });
  };
  P.text = function (c, t, x, y, color, align) {
    c.textAlign = align || 'left'; c.lineWidth = 3.5; c.lineJoin = 'round'; c.strokeStyle = 'rgba(10,20,24,.85)'; c.strokeText(t, x, y); c.fillStyle = color; c.fillText(t, x, y);
  };
  P.paint = function () {
    if (!this.w) return;
    var a = this.photo.getContext('2d'), c = this.top.getContext('2d'), r = this.r, self = this;
    a.setTransform(r, 0, 0, r, 0, 0); c.setTransform(r, 0, 0, r, 0, 0);
    a.clearRect(0, 0, this.w, this.h); c.clearRect(0, 0, this.w, this.h);
    this.status();
    if (!this.img) return;
    a.imageSmoothingEnabled = this.z < 3;
    a.drawImage(this.img, this.ox, this.oy, this.iw * this.z, this.ih * this.z);
    if (!this.hideShapes) this.shapes.forEach(function (q) { if (q.id !== self.cur) self.paintShape(c, q); });
    if (this.show !== 'none') this.paintPoints(c);
    var q = this.shape(); if (q && (!this.hideShapes || this.mode === 'scale')) this.paintShape(c, q, true);
    if (this.path.length) this.paintPath(c);
    if (this.band) { c.fillStyle = 'rgba(245,201,58,.14)'; c.strokeStyle = YELLOW; c.lineWidth = 1.5; c.fillRect(this.band.x, this.band.y, this.band.w, this.band.h); c.strokeRect(this.band.x, this.band.y, this.band.w, this.band.h); }
  };
  P.paintPoints = function (c) {
    var self = this, many = this.points.length > 60 && this.z < this.fitZoom() * 1.4, g = this.ghost;
    c.font = '600 12px -apple-system, "Segoe UI", Helvetica, Arial, sans-serif';
    this.points.forEach(function (p) {
      var on = self.sel.has(p.id);
      if (self.show === 'one' && !on) return;
      if (self.filter && !on && !self.filter(p)) return;
      var s = self.toScr(g && (on || g.all) ? { x: p.x + g.dx, y: p.y + g.dy } : p);
      if (s.x < -40 || s.y < -40 || s.x > self.w + 40 || s.y > self.h + 40) return;
      var R = on ? 8 : 5.5, col = p.label ? (self.colors[p.label] || '#fff') : '#fff';
      c.beginPath(); c.arc(s.x, s.y, R, 0, 7); c.lineWidth = on ? 5.5 : 4; c.strokeStyle = 'rgba(10,20,24,.7)'; c.stroke();
      c.lineWidth = on ? 3 : 2.2; c.strokeStyle = col; c.setLineDash(p.label ? [] : [3, 2.5]); c.stroke(); c.setLineDash([]);
      c.fillStyle = '#fff'; c.fillRect(s.x - 1, s.y - 1, 2, 2);
      if (on) { c.beginPath(); c.arc(s.x, s.y, R + 4.5, 0, 7); c.lineWidth = 2; c.strokeStyle = YELLOW; c.stroke(); }
      if (p.flag) { c.fillStyle = '#e5484d'; c.beginPath(); c.arc(s.x + R, s.y - R, 4, 0, 7); c.fill(); c.lineWidth = 1.2; c.strokeStyle = '#fff'; c.stroke(); }
      if (!self.hideLabels && (!many || on)) {
        var right = s.x > self.w - 90;
        self.text(c, p.id + (p.label ? ' ' + p.label : ''), s.x + (right ? -R - 6 : R + 6), s.y + 4, on ? YELLOW : '#fff', right ? 'right' : 'left');
      }
    });
  };
  P.paintShape = function (c, q, active) {
    var self = this, pts = q.pts.map(function (p) { return self.corner(p); }), col = q.kind === 'scale' ? YELLOW : (self.colors[q.label] || YELLOW);
    if (!pts.length) return;
    c.beginPath(); pts.forEach(function (p, i) { if (i) c.lineTo(p.x, p.y); else c.moveTo(p.x, p.y); });
    if (q.kind === 'area') { c.closePath(); c.globalAlpha = active ? 0.22 : 0.14; c.fillStyle = col; c.fill(); c.globalAlpha = 1; }
    c.lineJoin = 'round'; c.lineWidth = active ? 5 : 4; c.strokeStyle = 'rgba(10,20,24,.55)'; c.stroke();
    c.lineWidth = active ? 2.5 : 2; c.strokeStyle = col; c.stroke();
    // Name and size at the middle of an area, or beside the end of a line.
    if (!this.hideLabels || active) {
      c.font = '600 13px -apple-system, "Segoe UI", Helvetica, Arial, sans-serif';
      var at = q.kind === 'area' ? { x: 0, y: 0 } : pts[pts.length - 1];
      if (q.kind === 'area') { var b = [1e9, 1e9, -1e9, -1e9]; pts.forEach(function (p) { b = [Math.min(b[0], p.x), Math.min(b[1], p.y), Math.max(b[2], p.x), Math.max(b[3], p.y)]; }); at = { x: (b[0] + b[2]) / 2, y: (b[1] + b[3]) / 2 }; }
      var name = q.kind === 'scale' ? '' : q.name || q.label || '', size = q.kind === 'scale' ? Math.round(len(q.pts)) + ' pixels' : this.size(q.kind, q.pts), mid = q.kind === 'area' ? 'center' : 'left', dx = q.kind === 'area' ? 0 : 12;
      if (name) this.text(c, name, at.x + dx, at.y - 4, '#fff', mid);
      this.text(c, size, at.x + dx, at.y + (name ? 13 : 5), '#fff', mid);
    }
    if (!active) return;
    pts.forEach(function (p, i) {
      var s = self.verts.has(i), h = self.hover && self.hover.vertex === i, R = s || h ? 5.5 : 4.5;
      c.fillStyle = s ? YELLOW : '#fff'; c.strokeStyle = 'rgba(10,20,24,.9)'; c.lineWidth = 1.5; c.beginPath(); c.rect(p.x - R, p.y - R, 2 * R, 2 * R); c.fill(); c.stroke();
    });
    // A plus on the edge under the pointer shows where a corner would be added.
    if (this.hover && this.hover.edge && !this.drag) {
      var e = this.hover.edge; c.beginPath(); c.arc(e.x, e.y, 7, 0, 7); c.fillStyle = YELLOW; c.fill(); c.lineWidth = 1.5; c.strokeStyle = 'rgba(10,20,24,.9)'; c.stroke();
      c.beginPath(); c.moveTo(e.x - 3.5, e.y); c.lineTo(e.x + 3.5, e.y); c.moveTo(e.x, e.y - 3.5); c.lineTo(e.x, e.y + 3.5); c.stroke();
    }
  };
  P.paintPath = function (c) {
    var self = this, pts = this.path.map(function (p) { return self.corner(p); }), end = this.cursor && !this.drag ? this.cursor : null, close = this.nearStart(end);
    var all = end && !close ? pts.concat([end]) : pts;
    c.beginPath(); all.forEach(function (p, i) { if (i) c.lineTo(p.x, p.y); else c.moveTo(p.x, p.y); });
    if (this.mode === 'area' && all.length > 2) { c.save(); c.closePath(); c.fillStyle = 'rgba(245,201,58,.18)'; c.fill(); c.restore(); }
    c.lineWidth = 4; c.strokeStyle = 'rgba(10,20,24,.55)'; c.stroke(); c.lineWidth = 2; c.strokeStyle = YELLOW; c.stroke();
    pts.forEach(function (p, i) { var R = i === 0 && close ? 8 : 4; c.beginPath(); c.arc(p.x, p.y, R, 0, 7); c.fillStyle = i === 0 && self.mode === 'area' ? YELLOW : '#fff'; c.fill(); c.lineWidth = 1.5; c.strokeStyle = 'rgba(10,20,24,.9)'; c.stroke(); });
    var img = end && !close ? this.path.concat([this.toImg(end.x, end.y)]) : this.path;
    if (end && img.length > (this.mode === 'area' ? 2 : 1)) { c.font = '600 13px -apple-system, "Segoe UI", Helvetica, Arial, sans-serif'; this.text(c, this.mode === 'scale' ? Math.round(len(img)) + ' pixels' : this.size(this.mode, img), end.x + 14, end.y - 10, '#fff'); }
  };
  P.nearStart = function (p) { if (!p || this.mode !== 'area' || this.path.length < 3) return false; var s = this.corner(this.path[0]); return Math.hypot(s.x - p.x, s.y - p.y) < 10; };

  // What is under the pointer -------------------------------------------------
  P.hit = function (x, y) {
    var best = null, d = 16, self = this;
    if (this.show === 'none') return null;
    this.points.forEach(function (p) {
      if (self.filter && !self.sel.has(p.id) && !self.filter(p)) return;
      var s = self.toScr(p), e = Math.hypot(s.x - x, s.y - y); if (e < d) { d = e; best = p; }
    });
    return best;
  };
  P.hitVertex = function (x, y) {
    var q = this.shape(), best = -1, d = 10, self = this;
    if (!q || this.path.length || this.mode === 'move' || this.mode === 'shift') return -1;
    q.pts.forEach(function (p, i) { var s = self.corner(p), e = Math.hypot(s.x - x, s.y - y); if (e < d) { d = e; best = i; } });
    return best;
  };
  P.edgeOf = function (q, x, y, d) {
    var best = null, n = q.pts.length, i, e;
    for (i = 0; i < (q.kind === 'area' ? n : n - 1); i++) { e = onEdge(this.corner(q.pts[i]), this.corner(q.pts[(i + 1) % n]), x, y); if (e.d < d) { d = e.d; best = e; best.i = i; } }
    return best;
  };
  P.hitEdge = function (x, y) { var q = this.shape(); return !q || q.kind === 'scale' || this.path.length || this.mode === 'move' || this.mode === 'shift' ? null : this.edgeOf(q, x, y, 8); };
  P.hitShape = function (x, y) {
    if (this.hideShapes) return null;
    var self = this, hits = this.shapes.filter(function (q) { return self.edgeOf(q, x, y, 8) || q.kind === 'area' && inside(q.pts.map(function (p) { return self.corner(p); }), x, y); });
    // The smallest one, so that an outline inside another can be reached.
    return hits.sort(function (a, b) { return (a.kind === 'area' ? area(a.pts) : 0) - (b.kind === 'area' ? area(b.pts) : 0); })[0] || null;
  };

  // Mouse -----------------------------------------------------------------------
  P.down = function (e) {
    if (!this.img) return;
    if (this.timer) this.settle();
    this.box.focus({ preventScroll: true });
    this.top.setPointerCapture(e.pointerId);
    var x = e.offsetX, y = e.offsetY, many = e.shiftKey || e.ctrlKey || e.metaKey, q = this.shape(), v, edge;
    this.drag = { x: x, y: y, ox: this.ox, oy: this.oy, moved: false, kind: 'pan', shift: many };
    if (e.button !== 0) { this.drag.other = true; return; }
    v = this.hitVertex(x, y);
    if (v >= 0) {
      this.drag.kind = 'verts'; this.drag.vertex = v; this.drag.had = this.verts.has(v);
      if (many) { if (this.drag.had) this.verts.delete(v); else this.verts.add(v); }
      else if (!this.drag.had) this.verts = new Set([v]);
      this.drag.from = q.pts.map(function (p) { return { x: p.x, y: p.y }; }); this.draw(); return;
    }
    this.drag.hit = this.drawing() ? null : this.hit(x, y);
    edge = !this.drag.hit && !many && this.hitEdge(x, y);
    if (edge) {
      q.pts.splice(edge.i + 1, 0, this.toImg(edge.x, edge.y)); this.verts = new Set([edge.i + 1]);
      this.drag.kind = 'verts'; this.drag.vertex = edge.i + 1; this.drag.added = true;
      this.drag.from = q.pts.map(function (p) { return { x: p.x, y: p.y }; }); this.hover = { vertex: edge.i + 1 }; this.draw(); return;
    }
    var p = this.drag.hit;
    if (this.mode === 'move' && p) { if (!this.sel.has(p.id)) this.pick([p.id]); this.drag.kind = 'move'; }
    else if (this.mode === 'shift') this.drag.kind = 'shift';
    else if (many && !p && !this.path.length && this.mode !== 'scale') this.drag.kind = 'band';
  };
  P.move = function (e) {
    var x = e.offsetX, y = e.offsetY, d = this.drag, self = this;
    this.cursor = { x: x, y: y };
    if (!d) {
      var v = this.hitVertex(x, y), edge = v < 0 && !e.shiftKey && !(this.mode === 'select' && this.hit(x, y)) && this.hitEdge(x, y), old = this.hover;
      this.hover = v >= 0 ? { vertex: v } : edge ? { edge: edge } : null;
      this.top.style.cursor = v >= 0 ? 'move' : edge ? 'copy' : '';
      if (this.path.length || this.hover || old) this.draw();
      return;
    }
    var dx = x - d.x, dy = y - d.y;
    if (!d.moved && Math.hypot(dx, dy) < (d.added ? 2 : 4)) return;
    d.moved = true;
    if (d.kind === 'pan') { this.ox = d.ox + dx; this.oy = d.oy + dy; this.fitted = false; }
    if (d.kind === 'verts') {
      if (!this.verts.has(d.vertex)) this.verts.add(d.vertex);
      var q = this.shape(); this.verts.forEach(function (i) { q.pts[i] = self.clamp({ x: d.from[i].x + dx / self.z, y: d.from[i].y + dy / self.z }); });
      this.card();
    }
    if (d.kind === 'move' || d.kind === 'shift') this.ghost = { dx: dx / this.z, dy: dy / this.z, all: d.kind === 'shift' };
    if (d.kind === 'band') this.band = { x: Math.min(x, d.x), y: Math.min(y, d.y), w: Math.abs(dx), h: Math.abs(dy) };
    this.draw();
  };
  P.up = function (e) {
    var d = this.drag; this.drag = null; if (!d) return;
    var self = this, q = this.shape();
    if (d.kind === 'verts') {
      if (d.moved || d.added) this.save(q); else if (!d.shift) this.verts = new Set([d.vertex]);
    } else if (d.moved && this.ghost) {
      this.settle();
    } else if (d.moved && this.band) {
      var b = this.band, has = function (s) { return s.x >= b.x && s.x <= b.x + b.w && s.y >= b.y && s.y <= b.y + b.h; }; this.band = null;
      if (q) q.pts.forEach(function (p, i) { if (has(self.corner(p))) self.verts.add(i); });
      else this.pick(this.points.filter(function (p) { return has(self.toScr(p)) && (!self.filter || self.filter(p)); }).map(function (p) { return p.id; }));
    } else if (!d.moved && !d.other && e.button === 0) {
      if (this.drawing()) {
        if (this.nearStart({ x: d.x, y: d.y })) { this.finishPath(); return; }
        if (!this.path.length) { this.pickShape(null); this.pick([]); this.ruler = null; }
        this.path.push(this.toImg(d.x, d.y));
        if (this.mode === 'scale' && this.path.length === 2) this.finishPath();
      } else if (d.hit) {
        if (d.shift) { if (this.sel.has(d.hit.id)) this.sel.delete(d.hit.id); else this.sel.add(d.hit.id); this.picked(); }
        else this.pick([d.hit.id]);
        if (this.cur != null) this.pickShape(null);
      } else if (!d.shift) {
        this.pick([]);
        var s = this.mode === 'select' ? this.hitShape(d.x, d.y) : null;
        this.pickShape(s ? s.id : null);
      }
    }
    this.draw();
  };
  P.clamp = function (p) { return { x: Math.max(0, Math.min(this.iw, p.x)), y: Math.max(0, Math.min(this.ih, p.y)) }; };

  // Outlines --------------------------------------------------------------------
  P.finishPath = function () {
    var self = this, pts = this.path.filter(function (p, i, a) { return !i || dist(p, a[i - 1]) * self.z > 2; });
    this.path = [];
    if (pts.length < (this.mode === 'area' ? 3 : 2)) { this.draw(); return; }
    if (this.mode === 'scale') { this.ruler = { kind: 'scale', pts: pts }; this.verts = new Set(); this.scaleCard(true); this.draw(); return; }
    var q = { id: this.next++, kind: this.mode, name: '', label: '', pts: pts };
    this.shapes.push(q); this.save(q); this.pickShape(q.id);
    if (on('opt_name')) { var n = el('shape_name'); if (n) n.focus(); }
  };
  P.save = function (q) {
    if (!q || q.kind === 'scale') return;
    send('shape', { photo: this.id, id: q.id, kind: q.kind, name: q.name || '', label: q.label || '', x: q.pts.map(function (p) { return p.x; }), y: q.pts.map(function (p) { return p.y; }) });
    this.card(); this.list();
  };
  P.pickShape = function (id) {
    if (id !== this.cur) this.verts = new Set();
    this.cur = id == null ? null : id; this.hover = null;
    document.body.classList.toggle('pc-has-shape', this.cur != null);
    this.card(); this.list(); this.draw();
  };
  P.dropVerts = function () {
    var q = this.shape(), need = q && q.kind === 'area' ? 3 : 2, self = this; if (!q || q.kind === 'scale' || !this.verts.size) return;
    if (this.verts.size === q.pts.length) { this.dropShape(); return; }
    if (q.pts.length - this.verts.size < need) { say(q.kind === 'area' ? 'An area needs at least three corners. Press Delete with no corner selected to remove the whole outline.' : 'A line needs two ends.'); return; }
    q.pts = q.pts.filter(function (p, i) { return !self.verts.has(i); }); this.verts = new Set(); this.hover = null; this.save(q); this.draw();
  };
  P.dropShape = function (id) {
    if (id == null) id = this.cur; if (id == null) return;
    this.shapes = this.shapes.filter(function (q) { return q.id !== id; }); send('shape_drop', { photo: this.id, id: id });
    this.pickShape(this.cur === id ? null : this.cur);
  };
  // The panel for the selected outline.
  P.card = function () {
    var q = this.cur == null ? null : this.shapes.find(function (s) { return s.id === S.cur; }), n = el('shape_name'); if (!el('shape_card')) return;
    el('shape_card').hidden = !q; if (!q) return;
    el('shape_title').textContent = q.kind === 'area' ? 'Area' : 'Length';
    el('shape_size').textContent = this.size(q.kind, q.pts);
    el('shape_meta').textContent = q.pts.length + (q.kind === 'area' ? ' corners' : ' points') + (this.scale ? '' : '. No scale set for this photo.');
    if (n !== document.activeElement) n.value = q.name || '';
    var b = Array.from(document.querySelectorAll('.pc-label')).find(function (x) { return x.dataset.label === q.label; });
    el('shape_label').textContent = q.label ? (b && b.title || q.label) : 'Click a label below to say what it is';
  };
  P.list = function () {
    var box = el('shape_list'), self = this; if (!box) return;
    box.innerHTML = this.shapes.length ? this.shapes.map(function (q) {
      return '<a href="#" data-shape="' + q.id + '"' + (q.id === self.cur ? ' class="on"' : '') + '><i style="background:' + esc(self.colors[q.label] || YELLOW) + '"></i><span>' + esc(q.name || q.label || (q.kind === 'area' ? 'Area' : 'Length')) + '</span><small>' + esc(self.size(q.kind, q.pts)) + '</small></a>';
    }).join('') : '<p class="pc-muted">None yet. Choose Area or Length and click on the photo.</p>';
  };
  // The scale is typed in a small panel on the photo.
  P.scaleCard = function (open) {
    var c = el('scale_card'); if (!c) return; c.hidden = !open; if (!open) return;
    el('scale_all_text').textContent = 'Use it for all ' + this.same + ' photos of this size'; el('scale_all').parentNode.hidden = !(this.same > 1);
    var i = el('scale_cm'); i.focus(); i.select();
  };
  P.saveScale = function () {
    var cm = parseFloat(el('scale_cm').value.replace(',', '.')), q = this.ruler; if (!q) return;
    if (!(cm > 0)) { say('Type the length of the line in centimeters.'); el('scale_cm').focus(); return; }
    this.scale = len(q.pts) / cm;
    send('scale', { photo: this.id, all: on('scale_all'), cm: cm, x: q.pts.map(function (p) { return p.x; }), y: q.pts.map(function (p) { return p.y; }) });
    this.ruler = null; this.verts = new Set(); this.scaleCard(false); this.setMode('select'); this.list(); this.box.focus({ preventScroll: true });
  };
  P.status = function () {
    var a = el('pc_scale_now'), z = el('pc_zoom_now'), t = el('pc_tape'), n = this.points.length, k;
    if (a) { a.textContent = this.scale ? this.scale.toFixed(1) + ' pixels per cm' : 'No scale set'; a.classList.toggle('off', !this.scale); }
    if (z && this.img) z.textContent = Math.round(100 * this.z / this.fitZoom()) + '%';
    if (t) { k = this.points.filter(function (p) { return p.label; }).length; t.style.setProperty('--done', n ? 100 * k / n + '%' : '0%'); el('pc_tape_text').textContent = n ? k + ' of ' + n + ' points labeled' : 'No points on this photo'; }
  };

  // Points ----------------------------------------------------------------------
  P.pick = function (ids) { if (this.timer) this.settle(); if (!ids.length && !this.sel.size) return; this.sel = new Set(ids); this.picked(); };
  P.picked = function () { Shiny.setInputValue('pc_selected', Array.from(this.sel), { priority: 'event' }); this.draw(); };
  P.step = function (n, openOnly) {
    var l = this.points; if (!l.length) return;
    var cur = l.findIndex(function (p) { return S.sel.has(p.id); }), i = cur, k;
    for (k = 0; k < l.length; k++) {
      i = (i + n + l.length) % l.length; if (cur < 0 && k === 0) i = n > 0 ? 0 : l.length - 1;
      if ((!openOnly || !l[i].label) && (!this.filter || this.filter(l[i]))) break;
    }
    if (this.cur != null) this.pickShape(null);
    this.pick([l[i].id]);
    var s = this.toScr(l[i]);
    if (!this.fitted && (on('pc_follow') || s.x < this.clear().l || s.y < this.clear().t || s.x > this.clear().r - 20 || s.y > this.clear().b)) this.center(l[i]);
  };
  P.setMode = function (m) {
    if (this.timer) this.settle();
    var r = document.querySelector('input[name=mode][value=' + m + ']'); if (r && !r.checked) { r.checked = true; Shiny.setInputValue('mode', m); }
    this.mode = m; this.path = []; this.ghost = null; this.ruler = null; this.verts = new Set(); this.hover = null; this.box.dataset.mode = m; this.top.style.cursor = '';
    this.scaleCard(false); if (m === 'move' || m === 'shift' || m === 'scale') this.pickShape(null);
    this.draw();
  };

  P.key = function (e) {
    if (!this.img || !this.box.offsetParent) return;
    var t = e.target, typing = t && (t.tagName === 'INPUT' && t.type !== 'checkbox' && t.type !== 'range' && t.type !== 'radio' || t.tagName === 'TEXTAREA' || t.tagName === 'SELECT' || t.isContentEditable);
    if (t && t.id === 'scale_cm' && e.key === 'Enter') { e.preventDefault(); this.saveScale(); return; }
    if (t && t.id === 'shape_name' && e.key === 'Enter') { e.preventDefault(); this.box.focus({ preventScroll: true }); return; }
    if (document.querySelector('.modal.show, .modal.in')) return;
    if (e.key === 'Escape') {
      if (typing) t.blur();
      if (this.path.length) this.path = []; else if (this.ruler) { this.ruler = null; this.scaleCard(false); } else if (this.verts.size) this.verts = new Set(); else if (this.cur != null) this.pickShape(null); else { this.ghost = null; this.pick([]); }
      this.draw(); return;
    }
    if (typing) return;
    var ctrl = e.ctrlKey || e.metaKey, k = e.key.toLowerCase(), q = this.shape(), self = this;
    if (ctrl && k === 'z') { e.preventDefault(); if (this.path.length) { this.path.pop(); this.draw(); } else { if (this.timer) this.settle(); send('undo'); } return; }
    if (ctrl && k === 'a') { e.preventDefault(); if (q) { this.verts = new Set(q.pts.map(function (p, i) { return i; })); this.draw(); } else this.pick(this.points.filter(function (p) { return !self.filter || self.filter(p); }).map(function (p) { return p.id; })); return; }
    if (ctrl || e.altKey) return;
    if (k === 'delete' || k === 'backspace') { e.preventDefault(); if (this.path.length) { this.path.pop(); this.draw(); } else if (this.verts.size) this.dropVerts(); else if (this.cur != null) this.dropShape(); return; }
    var arrow = { arrowleft: [-1, 0], arrowright: [1, 0], arrowup: [0, -1], arrowdown: [0, 1] }[k];
    if (arrow && (this.mode === 'move' || this.mode === 'shift' || q)) { e.preventDefault(); this.nudge(arrow, e.shiftKey ? 10 : 1); return; }
    var tool = { v: 'select', m: 'move', s: 'shift', c: 'scale', l: 'length', a: 'area' }[k];
    if (tool) { this.setMode(tool); return; }
    if (k === 'arrowright' || k === 'tab' && !e.shiftKey) { e.preventDefault(); this.step(1); }
    else if (k === 'arrowleft' || k === 'tab') { e.preventDefault(); this.step(-1); }
    else if (k === 'enter') { if (this.path.length) this.finishPath(); }
    else if (k === '/') { e.preventDefault(); var f = el('pc_find_label'); if (f) f.focus(); }
    else if (k === 'f') { if (this.sel.size) send('flag', { photo: this.id, points: Array.from(this.sel) }); }
    else if (k === 'h') { var r = document.querySelector('input[name=show_points][value=' + (this.show === 'none' ? 'all' : 'none') + ']'); if (r) r.click(); }
    else if (k === 'n' || k === 'p') { var g = el(k === 'n' ? 'next_photo' : 'prev_photo'); if (g) g.click(); }
    else if (k === '0') this.fit();
    else if (k === '+' || k === '=') this.zoomAt(this.w / 2, this.h / 2, 1.4);
    else if (k === '-') this.zoomAt(this.w / 2, this.h / 2, 1 / 1.4);
    else if (/^[1-9]$/.test(k)) { var b = document.querySelectorAll('.pc-label.pc-quick')[+k - 1]; if (b) b.click(); }
  };

  // Arrow keys move things a pixel at a time. Quick presses are saved together
  // as one edit, half a second after the last one.
  P.nudge = function (a, k) {
    var all = this.mode === 'shift', self = this, q = this.shape();
    if (this.mode !== 'move' && !all) {
      var use = this.verts.size ? this.verts : new Set(q.pts.map(function (p, i) { return i; }));
      use.forEach(function (i) { q.pts[i] = self.clamp({ x: q.pts[i].x + a[0] * k, y: q.pts[i].y + a[1] * k }); }); this.nudged = q; this.card();
    } else {
      if (!all && !this.sel.size) return;
      var g = this.ghost = this.ghost || { dx: 0, dy: 0, all: all };
      g.dx += a[0] * k; g.dy += a[1] * k;
    }
    this.draw(); clearTimeout(this.timer);
    this.timer = setTimeout(function () { self.settle(); }, 500);
  };
  P.settle = function () {
    clearTimeout(this.timer); this.timer = null;
    if (this.nudged) { var n = this.nudged; this.nudged = null; this.save(n); }
    var g = this.ghost, self = this; this.ghost = null; if (!g) return;
    var dx = Math.round(g.dx), dy = Math.round(g.dy); if (!dx && !dy) { this.draw(); return; }
    if (g.all) send('shift', { photo: this.id, dx: dx, dy: dy });
    else send('move', { photo: this.id, points: Array.from(this.sel), dx: dx, dy: dy });
    // Show the new place at once; the saved values follow from R.
    this.points.forEach(function (p) { if (g.all || self.sel.has(p.id)) { p.x += dx; p.y += dy; } });
    this.draw();
  };

  P.load = function (m) {
    var self = this, samePhoto = m.photo === this.id && !!this.img, same = m.photo === this.id && m.url === this.url;
    if (!same && this.timer) this.settle();
    this.points = m.points; this.colors = m.colors; this.scale = m.scale || null; this.same = m.same || 1; this.next = m.next_shape;
    if (!(this.drag && this.drag.kind === 'verts') && !this.nudged) this.shapes = (m.shapes || []).map(function (q) { q.pts = q.x.map(function (x, i) { return { x: x, y: q.y[i] }; }); return q; });
    this.url = m.url;
    if (!samePhoto && !same) {
      this.sel = new Set(); this.path = []; this.ghost = null; this.ruler = null; this.id = m.photo; this.scaleCard(false);
      Shiny.setInputValue('pc_selected', [], { priority: 'event' }); this.pickShape(null);
    } else {
      var ids = new Set(m.points.map(function (p) { return p.id; })); this.sel = new Set(Array.from(this.sel).filter(function (i) { return ids.has(i); }));
      var q = this.shapes.find(function (s) { return s.id === self.cur; });
      if (this.cur != null && !q) this.pickShape(null); else if (q) this.verts = new Set(Array.from(this.verts).filter(function (i) { return i < q.pts.length; }));
      this.card(); this.list();
    }
    if (same && this.img) { this.draw(); return; }
    if (!m.url) { this.img = null; this.box.classList.add('pc-missing'); this.draw(); return; }
    this.box.classList.remove('pc-missing'); this.box.classList.add('pc-loading');
    var url = m.url, w = m.width, h = m.height;
    fetch(url).then(function (r) { if (!r.ok) throw new Error('photo'); return r.blob(); })
      // Points were placed on the photo as stored, so ignore any rotation tag.
      .then(function (b) { return createImageBitmap(b, { imageOrientation: 'none' }).catch(function () { return createImageBitmap(b); }); })
      .then(function (bmp) {
        if (self.url !== url) return;
        self.img = bmp; self.iw = w; self.ih = h; self.box.classList.remove('pc-loading');
        self.resize(); if (!samePhoto) self.fit(); else self.draw(); if (self.wait) { var q = self.wait; self.wait = null; self.center(q.p, q.zoom); }
        self.card(); self.list(); self.box.setAttribute('data-ready', self.id);
      }).catch(function () { if (self.url === url) { self.img = null; self.box.classList.remove('pc-loading'); self.box.classList.add('pc-missing'); self.draw(); } });
  };

  // Strip builder -----------------------------------------------------------
  function Strip(box) {
    this.box = box; this.items = []; this.z = 1; var self = this, d = null;
    box.addEventListener('pointerdown', function (e) {
      var t = e.target.closest('.pc-tile'); if (!t) return; e.preventDefault(); box.setPointerCapture(e.pointerId);
      var i = +t.dataset.i, rest = el('strip_rest') && el('strip_rest').checked;
      d = { i: i, x: e.clientX, y: e.clientY, from: self.items.map(function (o) { return [o.x, o.y]; }), rest: rest, sl: box.scrollLeft };
      self.sel = i; self.render();
    });
    box.addEventListener('pointermove', function (e) {
      if (!d) return; var dx = (e.clientX - d.x) / self.z, dy = (e.clientY - d.y) / self.z;
      self.items.forEach(function (o, k) { if (k === d.i || d.rest && k > d.i) { o.x = Math.round(d.from[k][0] + dx); o.y = Math.round(d.from[k][1] + dy); } });
      self.place();
    });
    box.addEventListener('pointerup', function () { if (!d) return; d = null; self.save(); });
    box.addEventListener('keydown', function (e) {
      var a = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[e.key]; if (!a || self.sel == null) return;
      e.preventDefault(); var k = e.shiftKey ? 10 : 1, rest = el('strip_rest') && el('strip_rest').checked;
      self.items.forEach(function (o, i) { if (i === self.sel || rest && i > self.sel) { o.x += a[0] * k; o.y += a[1] * k; } }); self.place(); self.save();
    });
  }
  Strip.prototype.save = function () { Shiny.setInputValue('strip_moved', { x: this.items.map(function (o) { return o.x; }), y: this.items.map(function (o) { return o.y; }), nonce: Math.random() }, { priority: 'event' }); };
  Strip.prototype.load = function (m) { this.items = m.items; this.sel = null; this.render(); };
  Strip.prototype.render = function () {
    var self = this, h = Math.max.apply(null, this.items.map(function (o) { return o.h; }).concat([1])); this.z = 190 / h;
    this.box.innerHTML = '<div class="pc-lane">' + this.items.map(function (o, i) { return '<img draggable="false" class="pc-tile' + (i === self.sel ? ' on' : '') + (o.match ? ' match' : '') + '" data-i="' + i + '" src="' + o.url + '" title="' + o.name.replace(/"/g, '') + '" style="z-index:' + (self.items.length - i) + '">'; }).join('') + '</div>';
    this.place();
  };
  Strip.prototype.place = function () {
    var z = this.z, x0 = Math.min.apply(null, this.items.map(function (o) { return o.x; })), y0 = Math.min.apply(null, this.items.map(function (o) { return o.y; })), lane = this.box.firstChild, W = 0, H = 0;
    this.items.forEach(function (o, i) { var t = lane.children[i], x = (o.x - x0) * z + 20, y = (o.y - y0) * z + 20; t.style.left = x + 'px'; t.style.top = y + 'px'; t.style.width = o.w * z + 'px'; t.style.height = o.h * z + 'px'; W = Math.max(W, x + o.w * z); H = Math.max(H, y + o.h * z); });
    lane.style.width = W + 20 + 'px'; lane.style.height = H + 20 + 'px';
  };

  var strip = null;
  function ed() { if (!S && el('pc_editor')) S = new Editor(el('pc_editor')); return S; }
  $(document).on('shown.bs.tab', function () { window.scrollTo(0, 0); });
  Shiny.addCustomMessageHandler('pc_state', function (m) { document.body.classList.toggle('no-project', !m.project); });
  Shiny.addCustomMessageHandler('pc_photo', function (m) { if (ed()) S.load(m); });
  // The mode changes in the browser at once, so a quick click after it counts.
  document.addEventListener('change', function (e) {
    if (!ed()) return;
    if (e.target.name === 'mode') { S.setMode(e.target.value); S.box.focus({ preventScroll: true }); }
    if (e.target.name === 'show_points') { S.show = e.target.value; S.draw(); S.box.focus({ preventScroll: true }); }
    if (e.target.id === 'show_shapes') { S.hideShapes = !e.target.checked; if (S.hideShapes) S.pickShape(null); S.draw(); }
    if (e.target.id === 'shape_name') { var q = S.shape(); if (q && (q.name || '') !== e.target.value.trim()) { q.name = e.target.value.trim(); S.save(q); S.draw(); } }
  });
  document.addEventListener('click', function (e) {
    if (!S) return;
    var a = e.target.closest('[data-shape]');
    if (a) { e.preventDefault(); var id = +a.dataset.shape, q = S.shapes.find(function (s) { return s.id === id; }); if (S.drawing()) S.setMode('select'); S.pick([]); S.pickShape(id); if (q && !S.fitted) S.center(q.pts[0]); S.box.focus({ preventScroll: true }); return; }
    var b = e.target.closest('[data-do]'); if (!b) return; e.preventDefault();
    var d = b.dataset.do;
    if (d === 'shape_drop') S.dropShape();
    if (d === 'shape_done') S.pickShape(null);
    if (d === 'scale_save') { S.saveScale(); return; }
    if (d === 'scale_cancel') { S.ruler = null; S.scaleCard(false); S.setMode('select'); }
    if (d === 'scale_mode') S.setMode('scale');
    if (d === 'zoom_in') S.zoomAt(S.w / 2, S.h / 2, 1.5);
    if (d === 'zoom_out') S.zoomAt(S.w / 2, S.h / 2, 1 / 1.5);
    if (d === 'zoom_fit') S.fit();
    S.box.focus({ preventScroll: true });
  });
  Shiny.addCustomMessageHandler('pc_view', function (m) {
    if (!ed()) return;
    if ('labels' in m) S.hideLabels = !m.labels;
    if ('filter' in m) { var f = m.filter; S.filter = f === 'all' ? null : f === 'open' ? function (p) { return !p.label; } : f === 'flagged' ? function (p) { return p.flag; } : function (p) { return p.label === f.slice(6); }; }
    if (m.css) S.photo.style.filter = m.css;
    S.draw();
  });
  Shiny.addCustomMessageHandler('pc_pick', function (m) { if (ed()) { S.pickShape(null); S.pick([].concat(m.points)); var p = S.points.find(function (q) { return S.sel.has(q.id); }); if (p && S.box.classList.contains('pc-loading')) S.wait = { p: p, zoom: m.zoom }; else if (p) S.center(p, m.zoom ? Math.max(S.z, m.zoom) : null); } });
  Shiny.addCustomMessageHandler('pc_strip', function (m) { if (!strip && el('pc_strip')) strip = new Strip(el('pc_strip')); if (strip) strip.load(m); });

  // A label goes to the selected outline, or to the selected points.
  document.addEventListener('click', function (e) {
    var b = e.target.closest('.pc-label'); if (!b) return;
    var label = b.dataset.label, q = S && S.cur != null ? S.shape() : null;
    if (q && q.kind !== 'scale') { q.label = label; S.save(q); S.draw(); S.box.focus({ preventScroll: true }); return; }
    if (!S || !S.sel.size) { say('Click a point or an outline first.'); return; }
    var next = on('pc_next') && S.sel.size === 1, ids = Array.from(S.sel);
    S.points.forEach(function (p) { if (S.sel.has(p.id)) p.label = label; });
    send('label', { photo: S.id, points: ids, label: label });
    if (next) S.step(1, S.points.some(function (p) { return !p.label; })); else S.draw();
    S.box.focus({ preventScroll: true });
  });
  document.addEventListener('input', function (e) {
    if (e.target.id !== 'pc_find_label') return;
    var q = e.target.value.trim().toLowerCase();
    document.querySelectorAll('#label_buttons .pc-label').forEach(function (b) { b.style.display = !q || b.textContent.toLowerCase().indexOf(q) >= 0 ? '' : 'none'; });
  });
  document.addEventListener('keydown', function (e) {
    if (e.target.id !== 'pc_find_label' || e.key !== 'Enter') return;
    var b = Array.from(document.querySelectorAll('#label_buttons .pc-label')).filter(function (x) { return x.style.display !== 'none'; });
    // An exact code wins over a partial match.
    var q = e.target.value.trim().toLowerCase(), x = b.find(function (z) { return z.dataset.label.toLowerCase() === q; }) || b[0];
    if (x) { x.click(); e.target.value = ''; e.target.dispatchEvent(new Event('input', { bubbles: true })); e.target.blur(); }
  });
  // Folder window, label table, and links that only need to tell R what was clicked.
  document.addEventListener('click', function (e) {
    var b = e.target.closest('[data-pc]'); if (!b) return; e.preventDefault();
    Shiny.setInputValue(b.dataset.pc, { value: b.dataset.value, nonce: Math.random() }, { priority: 'event' });
  });
  document.addEventListener('change', function (e) {
    var t = e.target.closest('[data-label-field]'); if (!t) return;
    Shiny.setInputValue('label_edit', { label: t.dataset.of, field: t.dataset.labelField, value: t.type === 'checkbox' ? t.checked : t.value, nonce: Math.random() }, { priority: 'event' });
  });
  document.addEventListener('change', function (e) {
    if (!e.target.classList.contains('pc-tick')) return;
    Shiny.setInputValue('label_ticks', Array.from(document.querySelectorAll('.pc-tick:checked')).map(function (x) { return x.value; }), { priority: 'event' });
  });
  // The photo list. Rows are changed in place, so it does not jump or flicker.
  Shiny.addCustomMessageHandler('pc_list', function (m) {
    var box = el('photo_list'), rows = [].concat(m.rows || []); if (!box) return;
    var ids = rows.map(function (r) { return r.id; }).join('\n'), top = box.scrollTop;
    if (box.dataset.ids !== ids) {
      box.dataset.ids = ids;
      box.innerHTML = rows.length ? rows.map(function (r) {
        return '<a href="#" data-pc="pick_photo" data-value="' + esc(r.id) + '"><img loading="lazy" alt="" src="' + esc(m.thumb + encodeURIComponent(r.id)) + '" onerror="this.style.visibility=\'hidden\'"><span><b>' + esc(r.id) + '</b><small></small></span><em></em></a>';
      }).join('') : '<p class="pc-muted" style="padding:14px">No photos here.</p>';
      box.scrollTop = top;
    }
    rows.forEach(function (r, i) {
      var a = box.children[i]; if (!a) return;
      a.classList.toggle('on', r.id === m.current); a.classList.toggle('full', !!r.full);
      a.querySelector('small').textContent = r.status; a.querySelector('em').className = r.seen ? 'seen' : ''; a.querySelector('em').title = r.seen ? 'Reviewed' : '';
    });
    var now = box.querySelector('.on');
    if (now && (now.offsetTop < box.scrollTop || now.offsetTop > box.scrollTop + box.clientHeight - 50)) box.scrollTop = now.offsetTop - box.clientHeight / 2;
  });
  window.pcEditor = function () { return S; };
})();
