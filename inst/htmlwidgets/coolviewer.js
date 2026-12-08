HTMLWidgets.widget({
  name: "coolviewer",
  type: "output",

  factory: function(el, width, height) {
    var viewer   = null;
    var lastConf = null;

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
        ReactDOM.unmountComponentAtNode(el);
        viewer = null;
        el.innerHTML = "";
      }

      lastConf = viewconf;

      requestAnimationFrame(function() {
        hglib.viewer(el, viewconf, { bounded: true })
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
      return !!(viewer && el.querySelector("canvas"));   // PIXI renders into a canvas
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
