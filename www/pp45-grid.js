// A small spreadsheet editor. Values are sent through the standard Shiny input binding.
(function () {
  "use strict";
  function init(root) {
    const area = root.querySelector("textarea");
    if (!area || root.dataset.ready) return;
    root.dataset.ready = "true";
    const mode = root.dataset.mode, square = mode === "square";
    const wide = mode === "wide", fixed = Number(root.dataset.fixed);
    const initial = area.value.trimEnd().split(/\r?\n/).map(s => s.split("\t"));
    let rows = initial.map(a => a.slice());
    const box = document.createElement("div"), controls = document.createElement("div");
    box.className = "p45-grid-box";
    controls.className = "p45-grid-buttons";
    root.append(box, controls);
    function sync() {
      if (square) {
        rows[0] = [initial[0][0]].concat(rows.slice(1).map(r => r[0]));
        const h = box.querySelectorAll("tr:first-child th");
        rows[0].forEach((s, i) => { if (h[i]) h[i].textContent = s; });
      }
      area.value = rows.map(r => r.join("\t")).join("\n");
      area.dispatchEvent(new Event("input", {bubbles: true}));
      area.dispatchEvent(new Event("change", {bubbles: true}));
    }
    function addRow() {
      if (square) rows.forEach(r => r.push("0"));
      const row = Array(rows[0].length).fill("");
      if (square) {
        row.fill("0");
        row[0] = "D" + rows.length;
      }
      rows.push(row);
    }
    function addCol() {
      rows[0].push((fixed === 1 ? "L" : "Site ") + (rows[0].length - fixed + 1));
      rows.slice(1).forEach(r => r.push(""));
    }
    function paste(e, i, j) {
      const text = e.clipboardData.getData("text/plain").replace(/\r/g, "").replace(/\n+$/, "");
      if (!/[\n\t]/.test(text)) return;
      e.preventDefault();
      const data = text.split("\n").map(s => s.split("\t"));
      const width = j + Math.max(...data.map(r => r.length));
      if (!square && !wide && width > rows[0].length) {
        window.alert("The pasted selection has more columns than this table."); return;
      }
      while (rows.length < i + data.length || (square && rows[0].length < width)) addRow();
      while (wide && rows[0].length < width) addCol();
      data.forEach((r, a) => r.forEach((s, b) => {
        if (i + a > 0 || (wide && j + b >= fixed)) rows[i + a][j + b] = s.trim();
      }));
      render(); sync();
    }
    function render() {
      const table = document.createElement("table");
      rows.forEach((r, i) => {
        const tr = table.insertRow();
        r.forEach((s, j) => {
          const cell = document.createElement(i ? "td" : "th");
          tr.appendChild(cell);
          if (!i && !(wide && j >= fixed)) { cell.textContent = s; return; }
          const el = document.createElement("input");
          el.type = "text"; el.value = s; el.autocomplete = "off"; el.spellcheck = false;
          el.setAttribute("aria-label", rows[0][j] + " row " + i);
          el.addEventListener("input", () => { rows[i][j] = el.value.replace(/[\t\r\n]/g, " "); sync(); });
          el.addEventListener("paste", e => paste(e, i, j));
          cell.appendChild(el);
        });
      });
      box.replaceChildren(table);
    }
    function button(label, action) {
      const b = document.createElement("button");
      b.type = "button"; b.textContent = label;
      b.addEventListener("click", () => { action(); render(); sync(); });
      controls.appendChild(b);
    }
    button(square ? "+ Department" : "+ Row", addRow);
    button(square ? "− Department" : "− Row", () => {
      if (rows.length > 2) { rows.pop(); if (square) rows.forEach(r => r.pop()); }
    });
    if (wide) {
      button("+ Column", addCol);
      button("− Column", () => { if (rows[0].length > fixed + 1) rows.forEach(r => r.pop()); });
    }
    button("Reset", () => { rows = initial.map(r => r.slice()); });
    render();
    area.parentElement.style.display = "none";
  }
  function start() { document.querySelectorAll(".p45-grid").forEach(init); }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
  if (window.jQuery) window.jQuery(document).on("shiny:connected", start);
  // Tables created later by renderUI (aggregate planning data) are set up when they appear.
  new MutationObserver(start).observe(document.documentElement, {childList: true, subtree: true});
})();
