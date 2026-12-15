(function () {
  "use strict";

  $(function () {
    var app = $("#ctgui-app");
    if (!app.length) return;
    var specificationDirty = false;

    app.on("click", ".arg-help", function (event) {
      event.stopPropagation();
    });

    // A More arguments section can hold twenty fields; the filter keeps those
    // whose name or help text contains what is typed.
    app.on("input", ".ctgui-more-filter", function () {
      var query = this.value.trim().toLowerCase();
      $(this).closest(".ctgui-more-args").find(".ctgui-more-arg").each(function () {
        var text = this.getAttribute("data-search") || "";
        this.style.display = !query || text.indexOf(query) !== -1 ? "" : "none";
      });
    });

    // Explanations are shown by default because the interface is meant to be
    // followable by someone new to continuous-time models. Anyone who does not
    // need them says so once: the choice is remembered, so an experienced user
    // is not asked to dismiss the same text on every visit.
    var EXPLAIN_KEY = "ctsemgui.explanations";

    function readExplainPreference() {
      try {
        return window.localStorage.getItem(EXPLAIN_KEY) !== "brief";
      } catch (error) {
        // Private browsing and locked-down profiles deny storage; the default
        // is still the better one to land on.
        return true;
      }
    }

    function applyExplainPreference(full) {
      app.toggleClass("ctgui-explain-brief", !full);
      app.find("#toggle_explanations")
        .attr("aria-pressed", full ? "true" : "false")
        .text(full ? "Explanations: full" : "Explanations: brief");
    }

    applyExplainPreference(readExplainPreference());

    app.on("click", "#toggle_explanations", function () {
      var full = app.hasClass("ctgui-explain-brief");
      applyExplainPreference(full);
      try {
        window.localStorage.setItem(EXPLAIN_KEY, full ? "full" : "brief");
      } catch (error) {
        // Preference is not persisted, but the current session still honours it.
      }
    });

    app.on("click", "#toggle_app_width", function () {
      var expanded = app.toggleClass("ctgui-full-width").hasClass("ctgui-full-width");
      $(this)
        .attr("aria-pressed", expanded ? "true" : "false")
        .text(expanded ? "Use readable width" : "Use full width");
    });

    app.on("click", "#close_gui", function () {
      // Browsers permit this only for windows opened by script.  The server
      // action still reliably stops Shiny when the current tab cannot close.
      window.setTimeout(function () { window.close(); }, 0);
    });

    app.on("click", "#choose_fit_rds", function () {
      app.find("#load_fit_rds input[type='file']").trigger("click");
    });

    // Selectize normally focuses its search field first and opens on the
    // next click in some browser/input-binding combinations.  Opening after
    // the native mousedown keeps every variable selector one-click while
    // retaining normal keyboard creation and comma-separated entry.
    app.on("mousedown", ".selectize-control", function (event) {
      if ($(event.target).closest(".remove").length) return;
      var select = $(this).closest(".shiny-input-container").find("select")[0];
      var selectize = select && select.selectize;
      if (!selectize || selectize.isLocked) return;
      window.setTimeout(function () {
        selectize.focus();
        selectize.open();
      }, 0);
    });

    function specificationPayload() {
      var payload = {};
      [
        "latent_names", "manifest_names", "tdpred_names", "tipred_names",
        "id", "time", "type", "tipredDefault"
      ].forEach(function (id) {
        var control = app.find("#" + id);
        if (!control.length) return;
        payload[id] = control.is(":checkbox")
          ? control.prop("checked")
          : control.val();
      });
      app.find("[id^=\"manifest_type_\"]").each(function () {
        payload[this.id] = $(this).val();
      });
      return payload;
    }

    // The Specification controls are present while hidden.  A visual-editor
    // commit updates them asynchronously, so a tab switch must not treat their
    // older browser values as a newly authored specification.
    var specificationControls = [
      "#latent_names", "#manifest_names", "#tdpred_names", "#tipred_names",
      "#id", "#time", "#type", "#tipredDefault", "[id^='manifest_type_']"
    ].join(", ");
    // A choice in a Selectize control reaches its <select> as a change event
    // that Selectize triggers itself, with no originalEvent, as does a value
    // the server sends after a commit. A pointer or key press in the control
    // marks its changes as the user's until focus leaves it; without this, a
    // type, ID column or time model chosen with the mouse was never committed.
    var selectizeChoosing = null;
    app.on("mousedown keydown", ".selectize-control", function () {
      var select = $(this).closest(".shiny-input-container").find("select");
      selectizeChoosing = select.is(specificationControls) ? select[0] : null;
    });
    app.on("focusout", ".selectize-control", function () {
      selectizeChoosing = null;
    });
    app.on("input change", specificationControls, function (event) {
      if (event.originalEvent ||
          (event.type === "change" && this === selectizeChoosing)) {
        specificationDirty = true;
      }
    });

    app.on("click", ".ctgui-spec-add", function () {
      var kind = $(this).attr("data-add-role");
      var control = app.find("#" + kind + "_names")[0];
      var selectize = control && control.selectize;
      var dataColumns = app.find("#ctgui-spec-data-choices option").map(function () { return this.value; }).get();
      var current = selectize ? (selectize.items || []) : [];
      var latentText = String(app.find("#latent_names").val() || "");
      var latentNames = latentText.split(",").map(function (name) { return name.trim(); }).filter(Boolean);
      var manifestNames = String(app.find("#manifest_names").val() || "").split(",").map(function (name) { return name.trim(); }).filter(Boolean);
      var excluded = current.concat([String(app.find("#id").val() || "")]);
      if (kind === "manifest") excluded = excluded.concat(manifestNames, [String(app.find("#time").val() || "")]);
      if (!window.ctguiVariableEntryDialog) return;
      window.ctguiVariableEntryDialog({
        host: app[0], id: "specification", kind: kind,
        used: current, dataColumns: dataColumns, excluded: excluded, latentNames: latentNames,
        callback: function (name, measuring) {
          if (window.Shiny) Shiny.setInputValue("spec_add_variable", {
            kind: kind, name: name, measuring: measuring, nonce: Math.random()
          }, { priority: "event" });
        }
      });
    });

    app.on("show.bs.tab", "a[data-toggle=\"tab\"]", function () {
      if (window.Shiny) {
        // Bootstrap starts changing tabs before Shiny is guaranteed to flush
        // the control that just lost focus. Carry the authored values in the
        // same event so the server never rebuilds from stale input bindings.
        Shiny.setInputValue("tab_commit_nonce", {
          nonce: Math.random(),
          specification_authored: specificationDirty,
          specification: specificationDirty ? specificationPayload() : null
        }, { priority: "event" });
        specificationDirty = false;
      }
    });

    app.on("focusin click", ".matrix-cell input[type=\"text\"]", function () {
      var cell = $(this).closest(".matrix-cell");
      if (window.Shiny && cell.length) {
        Shiny.setInputValue("matrix_selected_cell", {
          matrix: cell.data("matrix"),
          row: cell.data("row"),
          col: cell.data("col")
        }, { priority: "event" });
      }
    });

    // Matrix text edits are saved on blur/change. This is especially
    // important when a fixed numeric value becomes a new free label: the
    // server must create its metadata row before the inspector can render.
    app.on("change", ".matrix-cell input[type=\"text\"]", function (event) {
      var cell = $(this).closest(".matrix-cell");
      // updateTextInput() synchronizes widgets after a canonical commit and
      // can emit a synthetic change. Only native user edits start commits.
      if (!event.originalEvent) return;
      if (window.Shiny && cell.length) {
        Shiny.setInputValue("matrix_selected_cell", {
          matrix: cell.data("matrix"),
          row: cell.data("row"),
          col: cell.data("col")
        }, { priority: "event" });
        // Keep the edited value and its commit signal in one message. A
        // document-level Shiny input binding may otherwise deliver the old
        // value after this delegated change handler has requested a rebuild.
        Shiny.setInputValue("matrix_commit_nonce", {
          nonce: Math.random(),
          id: this.id,
          value: $(this).val()
        }, { priority: "event" });
      }
    });

    var matrixMetadataTimer;
    app.on(
      "change",
      ".matrix-cell-inspector:not(.visual-path-inspector) input, " +
        ".matrix-cell-inspector:not(.visual-path-inspector) select",
      function () {
        clearTimeout(matrixMetadataTimer);
        matrixMetadataTimer = window.setTimeout(function () {
          if (window.Shiny) {
            Shiny.setInputValue("matrix_metadata_commit", Math.random(), { priority: "event" });
          }
        }, 100);
      }
    );

    var visualPathTimer;
    // Native change fires when edited text is blurred or tabbed away and
    // immediately for selectors/checkboxes. Avoid focusout itself: Shiny
    // can remove an inspector during rendering, and that focus loss must
    // not commit unchanged values and start a model-rebuild loop.
    app.on(
      "change",
      ".visual-path-inspector input, .visual-path-inspector select",
      function () {
        clearTimeout(visualPathTimer);
        visualPathTimer = window.setTimeout(function () {
          if (window.Shiny) {
            var payload = { nonce: Math.random() };
            app.find(".visual-path-inspector input, .visual-path-inspector select").each(function () {
              if (!this.id) return;
              if (this.type === "checkbox") payload[this.id] = this.checked;
              else payload[this.id] = $(this).val();
            });
            Shiny.setInputValue("visual_path_commit", payload, { priority: "event" });
          }
        }, 50);
      }
    );

    // A background fit leaves the rest of the interface usable, which is most
    // of the point of it: you can read the equations or set up a second
    // candidate while the first one runs. Only the controls that would change
    // the fit under way are disabled.
    app.on("click", "#run_fit", function () {
      app.find("#run_fit").prop("disabled", true).text("Fitting...");
      app.find("#assign_fit, #run_uncertainty").prop("disabled", true);
      app.find("#cancel_fit").prop("disabled", false);
    });

    if (window.Shiny) {
      Shiny.addCustomMessageHandler("ctgui-fit-finished", function (message) {
        app.find("#run_fit").prop("disabled", false).text("Fit model");
        app.find("#assign_fit, #run_uncertainty").prop("disabled", false);
        app.find("#cancel_fit").prop("disabled", true);
        if (message.beep) {
          try {
            var context = new (window.AudioContext || window.webkitAudioContext)();
            var oscillator = context.createOscillator();
            oscillator.connect(context.destination);
            oscillator.start();
            oscillator.stop(context.currentTime + 0.15);
          } catch (error) {
            // Audio feedback is optional; fitting remains complete if unavailable.
          }
        }
      });
    }
  });
}());
