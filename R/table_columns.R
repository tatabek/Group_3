# ============================================================
# SHOW / HIDE COLUMNS (shared by every module)
# File location: R/table_columns.R
# Function used by app.R: table_columns_ui (placed in the header of navbarPage)
#
# Adds a "Show / hide columns" menu above every result table of the application that has at
# least three columns. All columns are visible at the start. The first column always stays
# visible. The choice is kept when the table is recalculated. Tables with input fields are
# left alone, and downloaded files always contain all columns.
# ============================================================
library(shiny)

table_columns_ui <- function() {
  tagList(
    tags$style(HTML("
      .tc-menu{margin:2px 0 8px 0;font-size:13px;text-align:left;}
      .tc-menu summary{cursor:pointer;color:#0f766e;font-weight:600;display:list-item;width:fit-content;}
      .tc-menu label{font-weight:400;margin:4px 14px 0 0;white-space:nowrap;}
      .tc-menu input{margin:0 5px 0 0;vertical-align:middle;}
      .tc-menu button{border:none;background:none;color:#0f766e;text-decoration:underline;padding:0;}
    ")),
    tags$script(HTML("
    (function(){
      var hidden = {};                       // output id -> { column name: true }
      function headers(t){
        var r = t.tHead && t.tHead.rows[0];
        return r ? Array.prototype.map.call(r.cells, function(c, i){
          return c.textContent.trim() || ('Column ' + (i + 1)); }) : [];
      }
      function apply(box, tables){
        var h = hidden[box.id] || {};
        tables.forEach(function(t){
          var hs = headers(t);
          Array.prototype.forEach.call(t.rows, function(r){
            if (r.cells.length !== hs.length) return;
            hs.forEach(function(n, i){ r.cells[i].style.display = (i > 0 && h[n]) ? 'none' : ''; });
          });
        });
      }
      function menu(box, tables, names){
        var m = document.createElement('details');
        m.className = 'tc-menu'; m.dataset.names = names.join('|');
        var s = document.createElement('summary'); m.appendChild(s);
        function title(){
          var h = hidden[box.id] || {}, k = names.filter(function(n){ return h[n]; }).length;
          s.textContent = 'Show / hide columns' + (k ? ' (' + k + ' hidden)' : '');
        }
        names.forEach(function(n, i){
          if (i === 0) return;               // the first column identifies the row
          var l = document.createElement('label'), c = document.createElement('input');
          c.type = 'checkbox'; c.checked = !(hidden[box.id] || {})[n];
          c.addEventListener('change', function(){
            hidden[box.id] = hidden[box.id] || {};
            if (c.checked) delete hidden[box.id][n]; else hidden[box.id][n] = true;
            title(); apply(box, find(box));
          });
          l.appendChild(c); l.appendChild(document.createTextNode(n)); m.appendChild(l);
        });
        var b = document.createElement('button');
        b.type = 'button'; b.textContent = 'Show all';
        b.addEventListener('click', function(){
          hidden[box.id] = {};
          m.querySelectorAll('input').forEach(function(c){ c.checked = true; });
          title(); apply(box, find(box));
        });
        m.appendChild(b); title();
        return m;
      }
      function find(box){
        return Array.prototype.filter.call(box.querySelectorAll('table'), function(t){
          return t.closest('.shiny-html-output') === box && !t.querySelector('input,select,textarea');
        });
      }
      function update(){
        document.querySelectorAll('.shiny-html-output').forEach(function(box){
          var tables = find(box), names = tables.length ? headers(tables[0]) : [];
          var old = box.previousElementSibling;
          if (!old || !old.classList.contains('tc-menu')) old = null;
          if (names.length < 3) { if (old) old.remove(); return; }
          if (!old || old.dataset.names !== names.join('|')) {
            var m = menu(box, tables, names);
            if (old) { m.open = old.open; old.replaceWith(m); } else box.parentNode.insertBefore(m, box);
          }
          apply(box, tables);
        });
      }
      var waiting = false;
      function later(){
        if (waiting) return;
        waiting = true;
        setTimeout(function(){ waiting = false; update(); }, 30);
      }
      document.addEventListener('DOMContentLoaded', function(){
        new MutationObserver(later).observe(document.body, {childList: true, subtree: true});
        later();
      });
    })();
    "))
  )
}
