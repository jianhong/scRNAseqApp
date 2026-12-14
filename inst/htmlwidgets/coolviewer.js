HTMLWidgets.widget({
  name: "coolviewer",
  type: "output",

  factory: function(el, width, height) {
    var viewer   = null;
    var lastConf = null;
    const mount = document.createElement('div');
    mount.style.width = '100%';
    mount.style.height = '100%';
    el.appendChild(mount);
    
    const style = document.createElement('style');
      style.textContent = `
        .hg-overlay { position:absolute; inset:0; z-index:9999; display:flex; align-items:center;
          justify-content:center; background:transparent; cursor:wait; touch-action:none; }
        .hg-overlay[hidden] { display:none; }
        .hg-overlay.hg-visible { background:rgba(128,128,128,.35); }
        .hg-spin { visibility:hidden; width:40px; height:40px; box-sizing:border-box; border:4px solid #ddd;
          border-top-color:#0b6bcb; border-radius:50%; animation:hg-spin .8s linear infinite; }
        .hg-visible .hg-spin { visibility:visible; }
        @keyframes hg-spin { to { transform:rotate(360deg); } }`;
      document.head.appendChild(style);
    
      const overlay = Object.assign(document.createElement('div'), { className: 'hg-overlay', hidden: true });
      overlay.innerHTML = '<div class="hg-spin" role="status" aria-label="Loading tiles"></div>';
      // stop the wheel from zooming HiGlass or scrolling the page
      overlay.addEventListener('wheel', (e) => { e.preventDefault(); e.stopPropagation(); }, { passive: false });
      if (getComputedStyle(el).position === 'static') el.style.position = 'relative';
      el.appendChild(overlay);

    // watch the process of file loading in background since loading local file is very slow
    function watchHiGlassTiles({ onTile = () => {}, delay = 150, maxBlock = 30000 }) {
      const originalFetch = window.fetch;
      let pending = 0;
      let showTimer = null;
      let hideTimer = null;
      let maxTimer = null;
    
      function release() {
        clearTimeout(showTimer);
        clearTimeout(maxTimer);
        overlay.hidden = true;
        overlay.classList.remove('hg-visible');
      }
    
      function update() {
        clearTimeout(hideTimer);
        if (pending === 0) {
          // short grace period, so it doesn't flicker between back-to-back requests
          hideTimer = setTimeout(release, 200);
        } else if (overlay.hidden) {
          overlay.hidden = false; // blocks input right away, still invisible
          showTimer = setTimeout(() => overlay.classList.add('hg-visible'), delay);
          maxTimer = setTimeout(release, maxBlock); // never stay locked on a hung request
        }
      }
    
      window.fetch = async function (input, init) {
        const url = new URL(input instanceof Request ? input.url : input, location.href);
        const match = url.pathname.match(/\/(tiles|tileset_info)\/$/);
        if (!match) return originalFetch.call(window, input, init);
    
        const info = { type: match[1], ids: url.searchParams.getAll('d'), url: url.href };
        const start = performance.now();
        const done = (extra) => {
          pending -= 1;
          update();
          onTile({ ...info, ...extra, phase: 'end', ms: Math.round(performance.now() - start), pending });
        };
    
        pending += 1;
        update();
        onTile({ ...info, phase: 'start', pending });
    
        try {
          const response = await originalFetch.call(window, input, init);
          // wait for the body too, without delaying HiGlass
          response.clone().arrayBuffer().then(
            () => done({ ok: response.ok, status: response.status }),
            (error) => done({ ok: false, error }),
          );
          return response;
        } catch (error) {
          done({ ok: false, error });
          throw error;
        }
      };
    
      return () => { window.fetch = originalFetch; clearTimeout(hideTimer); release(); overlay.remove(); style.remove(); };
    }

    // ── Internal launch helper ─────────────────────────────────────────────
    function _launchViewer(viewconf) {
      console.log(viewconf)
      // Guard: React must be present
      if (typeof ReactDOM === "undefined") {
        console.error("[coolviewer] ReactDOM missing — check script load order");
        return;
      }
      if (typeof ReactDOM.render !== "function") {
        console.error("[coolviewer] ReactDOM.render missing — wrong React version?");
        return;
      }
      if (!document.contains(el)) {
        console.error("[coolviewer] el not in DOM yet");
        return;
      }
      if (el.offsetWidth === 0) {
        console.warn("[coolviewer] el has zero width");
      }

      // Tear down previous instance
      if (viewer) {
        ReactDOM.unmountComponentAtNode(mount);
        viewer = null;
        mount.innerHTML = "";
      }

      lastConf = viewconf;
      watchHiGlassTiles({});
      requestAnimationFrame(function() {
        hglib.viewer(mount, viewconf, { bounded: true })
          .then(function(hgApi) {
            viewer = hgApi;
            console.log("[coolviewer] viewer ready");
          })
          .catch(function(err) {
            console.error("[coolviewer] hglib.viewer error:", err);
          });
      });
    }

    function _alive() {
      return !!(viewer && mount.querySelector("canvas"));   // PIXI renders into a canvas
    }

    // ── htmlwidgets interface ──────────────────────────────────────────────
    return {
      renderValue: function(x) {
        console.log("[coolviewer] renderValue:", x);

        if (!x.viewconf) {
          console.error("[coolviewer] no viewconf provided");
          return;
        }

        _launchViewer(x.viewconf);
      },

      resize: function(width, height) {
        if (!_alive()) {
          // Retry if viewer failed due to zero-size container
          if (lastConf && width > 0 && height > 0) {
            _launchViewer(lastConf);
          }
          return;
        }
        viewer.setViewConfig(lastConf);
      }
    };
  }
});
