(function () {
  var THEME_KEY = "jj_playground_theme_v1";

  function applyTheme(t) {
    var next = t === "light" ? "light" : "dark";
    document.documentElement.dataset.theme = next;
    try { localStorage.setItem(THEME_KEY, next); } catch (_) {}
    var btn = document.getElementById("theme-toggle");
    if (btn) btn.textContent = next === "dark" ? "[light]" : "[dark]";
  }

  var initial = "dark";
  try {
    if (localStorage.getItem(THEME_KEY) === "light") initial = "light";
  } catch (_) {}
  applyTheme(initial);

  var vscRoot = document.getElementById("vscode-mount");
  if (vscRoot) {
    vscRoot.innerHTML = [
      '<section class="vscode-float" aria-label="VS Code workbench">',
      '  <header class="vsc-titlebar">pulse — Visual Studio Code</header>',
      '  <div class="vsc-body">',
      '    <aside class="vsc-sidebar">',
      '      <div class="vsc-sb-head">Explorer</div>',
      '      <div class="vsc-folder">▾ PULSE</div>',
      '      <div class="vsc-file"><span>Cargo.toml</span></div>',
      '      <div class="vsc-file"><span>README.md</span></div>',
      '      <div class="vsc-subfolder">▾ src</div>',
      '      <div class="vsc-file nested"><span>auth.rs</span></div>',
      '      <div class="vsc-file nested active mod"><span>config.rs</span><span class="badge">M</span></div>',
      '      <div class="vsc-file nested"><span>format.rs</span></div>',
      '      <div class="vsc-file nested"><span>main.rs</span></div>',
      '      <div class="vsc-sb-log-wrap">',
      '        <div class="vsc-sb-head">jj log</div>',
      '        <div class="vsc-sb-log">',
      '<div><span class="jj-bgreen">@</span>  <span class="jj-bmag">k</span><span class="jj-dim">mzpxqrw</span> <span class="jj-bblue">a</span><span class="jj-dim">9f4c2e1</span></div>',
      '<div><span class="jj-dim">│</span>  <span class="jj-byellow">(no description set)</span></div>',
      '<div><span class="jj-dim">│</span> ○  <span class="jj-mag">y</span><span class="jj-dim">tvnrwql</span> <span class="jj-blue">c</span><span class="jj-dim">41d08ab</span></div>',
      '<div><span class="jj-dim">├─╯</span>  WIP: tighten token check</div>',
      '<div><span class="jj-bcyan">◆</span>  <span class="jj-mag">q</span><span class="jj-dim">pzwlkmx</span> <span class="jj-mag">main</span> <span class="jj-blue">4</span><span class="jj-dim">e21a09f</span></div>',
      '<div>   Initial pulse CLI</div>',
      '        </div>',
      '      </div>',
      '    </aside>',
      '    <div class="vsc-sidebar-resizer" id="vsc-sidebar-resizer" title="Drag to resize"></div>',
      '    <div class="vsc-center">',
      '      <div class="vsc-editor">',
      '        <div class="vsc-tabs">',
      '          <div class="vsc-tab"><span>src/config.rs</span><span class="vsc-dot"></span></div>',
      '          <div class="vsc-tab-meta">UTF-8 · Rust</div>',
      '        </div>',
      '        <div class="vsc-code">',
      '          <div class="vsc-line"><span class="vsc-ln">1</span><span class="vsc-txt"><span class="s-kw">pub</span> <span class="s-kw">struct</span> <span class="s-key">Config</span> {</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">2</span><span class="vsc-txt">    <span class="s-kw">pub</span> service: &amp;<span class="s-kw">&#39;static</span> <span class="s-key">str</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">3</span><span class="vsc-txt">    <span class="s-kw">pub</span> port: <span class="s-key">u16</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">4</span><span class="vsc-txt">    <span class="s-kw">pub</span> timeout_ms: <span class="s-key">u64</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">5</span><span class="vsc-txt">    <span class="s-kw">pub</span> rate_limit: <span class="s-key">u32</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">6</span><span class="vsc-txt">}</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">7</span><span class="vsc-txt"> </span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">8</span><span class="vsc-txt"><span class="s-kw">pub</span> <span class="s-kw">fn</span> default_config() -&gt; <span class="s-key">Config</span> {</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">9</span><span class="vsc-txt">    <span class="s-key">Config</span> {</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">10</span><span class="vsc-txt">        service: <span class="s-str">&quot;pulse&quot;</span>,</span></div>',
      '          <div class="vsc-line changed"><span class="vsc-ln">11</span><span class="vsc-txt">        port: <span class="s-num">8080</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">12</span><span class="vsc-txt">        timeout_ms: <span class="s-num">5000</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">13</span><span class="vsc-txt">        rate_limit: <span class="s-num">100</span>,</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">14</span><span class="vsc-txt">    }</span></div>',
      '          <div class="vsc-line"><span class="vsc-ln">15</span><span class="vsc-txt">}</span></div>',
      '        </div>',
      '      </div>',
      '      <div class="vsc-panel">',
      '        <div class="vsc-ptabs">',
      '          <span class="vsc-ptab active">Terminal</span>',
      '          <span class="vsc-ptab">Graph</span>',
      '          <span class="vsc-ptab">Op log</span>',
      '        </div>',
      '        <div class="vsc-term" id="mock-term">',
      '<div><span class="p-user">dev@jj+git</span>:<span class="p-path">~/pulse</span>$ jj git init --colocate</div>',
      '<div class="jj-bgreen">Initialized repo in ".jj" (colocated with ".git")!</div>',
      '<div class="jj-cyan">Imported existing Git commits &amp; branches as jj bookmarks.</div>',
      '<div><span class="p-user">dev@jj+git</span>:<span class="p-path">~/pulse</span>$ jj st</div>',
      '<div>Working copy changes:</div>',
      '<div class="jj-cyan">M src/config.rs</div>',
      '<div>Working copy  (@) : <span class="jj-bmag">k</span><span class="jj-dim">mzpxqrw</span> <span class="jj-bblue">a</span><span class="jj-dim">9f4c2e1</span> <span class="jj-byellow">(no description set)</span></div>',
      '<div>Parent commit (@-): <span class="jj-mag">q</span><span class="jj-dim">pzwlkmx</span> <span class="jj-blue">4</span><span class="jj-dim">e21a09f</span> <span class="jj-mag">main</span><span class="jj-dim"> | </span>Initial pulse CLI</div>',
      '<div><span class="p-user">dev@jj+git</span>:<span class="p-path">~/pulse</span>$ <span class="jj-dim">_</span></div>',
      '        </div>',
      '      </div>',
      '    </div>',
      '  </div>',
      '  <footer class="vsc-status">',
      '    <span>@ kmzp a9f4c2 (colocated)   1 modified</span>',
      '    <span>Chapter 01 / 12</span>',
      '  </footer>',
      '</section>'
    ].join("\n");
  }

  var toggle = document.getElementById("theme-toggle");
  if (toggle) {
    toggle.addEventListener("click", function () {
      applyTheme(document.documentElement.dataset.theme === "dark" ? "light" : "dark");
    });
  }

  document.addEventListener("click", function (e) {
    var copyBtn = e.target.closest("[data-copy]");
    if (copyBtn) {
      var cmd = copyBtn.getAttribute("data-copy");
      if (navigator.clipboard && navigator.clipboard.writeText) {
        navigator.clipboard.writeText(cmd).catch(function () {});
      }
      var old = copyBtn.textContent;
      copyBtn.textContent = "copied";
      copyBtn.classList.add("copied");
      setTimeout(function () {
        copyBtn.textContent = old;
        copyBtn.classList.remove("copied");
      }, 1100);
    }

    var runBtn = e.target.closest("[data-run]");
    if (runBtn) {
      var term = document.getElementById("mock-term");
      if (term) {
        var rcmd = runBtn.getAttribute("data-run");
        var line = document.createElement("div");
        line.innerHTML = '<span class="p-user">dev@jj+git</span>:<span class="p-path">~/pulse</span>$ ' + rcmd;
        var out = document.createElement("div");
        out.className = "jj-dim";
        out.textContent = "(preview mode — ran command)";
        term.appendChild(line);
        term.appendChild(out);
        term.scrollTop = term.scrollHeight;
      }
    }
  });

  document.addEventListener("mousedown", function (e) {
    var handle = e.target && e.target.closest ? e.target.closest("#vsc-sidebar-resizer") : null;
    if (!handle) return;
    var body = handle.closest(".vsc-body");
    if (!body) return;
    e.preventDefault();
    handle.classList.add("is-dragging");
    var rect = body.getBoundingClientRect();
    function onMove(ev) {
      var w = Math.min(460, Math.max(190, Math.round(ev.clientX - rect.left)));
      body.style.setProperty("--vsc-sidebar-w", w + "px");
    }
    function onUp() {
      handle.classList.remove("is-dragging");
      document.removeEventListener("mousemove", onMove);
      document.removeEventListener("mouseup", onUp);
    }
    document.addEventListener("mousemove", onMove);
    document.addEventListener("mouseup", onUp);
  });
})();
