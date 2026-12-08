// Run: node --test tests/summaryTableWarnings.test.js
const test = require("node:test");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const vm = require("node:vm");

const root = path.join(__dirname, "..");
const read = (rel) => fs.readFileSync(path.join(root, rel), "utf8");

function loadSummaryTable(jQuery) {
  const window = { jQuery };
  const document = { readyState: "loading", addEventListener() {} };
  window.document = document;
  vm.runInContext(
    read("www/summaryTable.js"),
    vm.createContext({ window, document, jQuery }),
  );
  return window;
}

function warningClickHarness(raw, headers = {}, searchValue = "") {
  const handlers = {};
  const drawHandlers = {};
  const searchCalls = [];
  let drawCount = 0;
  const modal = { title: "", body: "", shown: false };
  const child = { html: "", shown: false };
  const cells = Array.from({ length: 42 }, (_, column) => ({
    __column: column,
    classes: new Set(),
  }));
  let modalExists = false;
  const rowData = [];
  rowData[18] = raw;
  rowData[19] = raw;

  function $(arg) {
    if (typeof arg === "string" && /^\s*<tr\b/.test(arg)) {
      return (arg.match(/<tr\b[\s\S]*?<\/tr>/g) || []).map(
        (outerHTML) => ({ nodeName: "tr", outerHTML }),
      );
    }
    if (arg && arg.__column !== undefined) {
      const api = {
        closest: () => ({}),
        toggleClass: (name, state) => {
          if (state) arg.classes.add(name);
          else arg.classes.delete(name);
        },
        text: (value) => {
          if (value === undefined) return arg.__text || "";
          arg.__text = value;
          return api;
        },
        attr: (name, value) => {
          arg.__attrs ||= {};
          if (value === undefined) return arg.__attrs[name];
          arg.__attrs[name] = value;
          return api;
        },
      };
      return api;
    }
    if (arg && arg.__header) return { text: () => arg.text };
    if (arg === "body")
      return {
        append: () => {
          modalExists = true;
        },
      };
    if (arg === "#summaryDetailModal") {
      return {
        length: modalExists ? 1 : 0,
        modal: () => {
          modal.shown = true;
        },
      };
    }
    if (arg === "#summaryDetailModalTitle") {
      return {
        text: (value) => {
          modal.title = value;
        },
      };
    }
    if (arg === "#summaryDetailModalBody") {
      return {
        html: (value) => {
          modal.body = value;
        },
      };
    }
    return {
      on: () => {},
      attr: () => {},
      keyup: () => {},
      val: () => searchValue,
      closest: () => ({}),
    };
  }
  const childApi = (html) => ({
    show: () => {
      child.html = html;
      child.shown = true;
    },
    hide: () => {
      child.shown = false;
    },
  });
  childApi.isShown = () => child.shown;
  childApi.hide = () => {
    child.shown = false;
    return childApi;
  };
  const table = {
    column: (index) => ({
      nodes: () => ({
        to$: () => ({
          css: () => {},
          each: (fn) => {
            fn.call(cells[index], 0, cells[index]);
          },
        }),
      }),
    }),
    columns: () => ({
      every: (fn) => {
        for (const [index, text] of Object.entries(headers)) {
          fn.call({
            index: () => Number(index),
            header: () => ({ __header: true, text }),
          });
        }
      },
    }),
    on: (event, selector, fn) => {
      if (typeof selector === "function") {
        (drawHandlers[event] ||= []).push(selector);
      } else handlers[selector] = fn;
    },
    row: () => ({ data: () => rowData, child: childApi }),
    cell: (td) => ({ index: () => ({ column: td.__column }) }),
    search: (value) => {
      searchCalls.push(value);
      return table;
    },
    draw: () => {
      drawCount += 1;
      return table;
    },
  };
  const window = loadSummaryTable($);
  window.initSummaryTableCallbacks(table);
  // Replays the registered draw callbacks, as DataTables would on each draw.
  const redraw = () => {
    for (const fn of drawHandlers["draw.dt"] || []) fn();
  };
  return {
    handlers,
    drawHandlers,
    redraw,
    modal,
    child,
    cells,
    rowData,
    window,
    searchCalls,
    drawCount: () => drawCount,
  };
}

test("warning cells are underlined only when a Sheet explanation matches", () => {
  const window = loadSummaryTable();
  window.warningExplanations = {
    "tabHiddenAt:": "The participant switched away from the study tab.",
    "tabVisibleAfterMs:": "The participant returned after the stated absence.",
  };
  const explained = window.formatWarningCellDisplay("tabHiddenAt:titlePage");
  assert.match(explained, /warning-has-explanation/);
  assert.match(explained, /tabHiddenAt:titlePage/);
  assert.match(
    window.formatWarningCellDisplay(
      "tabHiddenAt:titlePage<br>tabVisibleAfterMs:17000 at:titlePage",
    ),
    /warning-has-explanation/,
  );
  assert.doesNotMatch(
    window.formatWarningCellDisplay("an undocumented warning"),
    /warning-has-explanation/,
  );
});

test("explained warning clicks show raw details and Sheet explanations", () => {
  const h = warningClickHarness("tabHiddenAt:titlePage");
  h.window.warningExplanations = {
    "tabHiddenAt:": "The participant switched away from the study tab.",
  };
  h.handlers["td.warnC-control"].call({});
  assert.equal(h.modal.title, "Warning");
  assert.equal(h.modal.shown, true);
  assert.match(h.modal.body, /tabHiddenAt:titlePage/);
  assert.match(h.modal.body, /switched away from the study tab/);
  assert.equal(h.child.shown, false);
});

test("undocumented warning clicks open a raw-details modal", () => {
  const h = warningClickHarness("an undocumented warning");
  h.handlers["td.warnC-control"].call({});
  assert.equal(h.modal.title, "Warning");
  assert.equal(h.modal.shown, true);
  assert.equal(h.modal.body, "<p>an undocumented warning</p>");
  assert.equal(h.child.shown, false);
});

test("empty warning clicks do nothing", () => {
  const h = warningClickHarness("");
  h.handlers["td.warnC-control"].call({});
  assert.equal(h.modal.shown, false);
  assert.equal(h.child.shown, false);
});

test("recalibration explanation does not claim unrelated Block warnings", () => {
  const firstCsvCell = (line) => {
    if (!line.startsWith('"')) return line.split(",")[0];
    let value = "";
    for (let i = 1; i < line.length; i++) {
      if (line[i] !== '"') value += line[i];
      else if (line[i + 1] === '"') {
        value += '"';
        i++;
      } else break;
    }
    return value;
  };
  const names = read("data/warning_explanations.csv")
    .split(/\r?\n/)
    .slice(1)
    .filter(Boolean)
    .map(firstCsvCell);
  const window = loadSummaryTable();
  window.warningExplanations = Object.fromEntries(
    names.map((name) => [name, "explanation"]),
  );
  assert.doesNotMatch(
    window.formatWarningCellDisplay(
      "Block 2 was skipped for an unrelated reason",
    ),
    /warning-has-explanation/,
  );
  assert.match(
    window.formatWarningCellDisplay(
      "Block 2 restarted after mid-experiment recalibration: earlier rows used the old distance",
    ),
    /warning-has-explanation/,
  );
});

test("Error popup formatting remains unchanged when raw inclusion is optional", () => {
  const h = warningClickHarness("fullscreenExit");
  h.window.errorExplanations = { fullscreenExit: "Participant quit." };
  h.handlers["td.errorC-control"].call({});
  assert.equal(h.modal.title, "Error");
  assert.equal(
    h.modal.body,
    "<p><strong>fullscreenExit</strong><br>Participant quit.</p>",
  );
});

test("Warning popup delegates raw-plus-explanation formatting in one scan", () => {
  const src = read("www/summaryTable.js");
  const match = src.match(
    /function formatWarningPopupContent\(rawHtml\) \{([\s\S]*?)\n  \}/,
  );
  assert.ok(match);
  assert.doesNotMatch(match[1], /findAllNameMatches/);
  assert.match(match[1], /includeRaw:\s*true/);
});

test("Shiny can refresh the Warning explanation map", () => {
  const src = read("www/summaryTable.js");
  assert.match(
    src,
    /Shiny\.addCustomMessageHandler\(\s*"setWarningExplanations"/,
  );
});

test("R, DataTable, and CSS warning-explanation paths are wired", () => {
  assert.match(read("server.R"), /setWarningExplanations/);
  assert.match(read("ui.R"), /warning_explanations_json\(\)/);
  assert.match(read("R/report/summary_table.R"), /formatWarningCellDisplay/);
  assert.match(read("www/ui.css"), /warning-has-explanation/);
  assert.match(
    read("R/report/warning_explanations.R"),
    /load_warning_explanations/,
  );
});

test("detail cursor uses one shared class, never unconditional inline pointers", () => {
  const css = read("www/ui.css");
  assert.match(css, /\.summary-clickable[\s\S]*?cursor:\s*pointer;/);
  const js = read("www/summaryTable.js");
  assert.doesNotMatch(js, /\.css\(\{ cursor: "pointer" \}\)/);
});

test("Warning cursor tracks actual detail across redraws, including whitespace", () => {
  const h = warningClickHarness("tabHiddenAt:titlePage");
  assert.equal(h.cells[19].classes.has("summary-clickable"), true);
  h.rowData[19] = "   ";
  h.redraw();
  assert.equal(h.cells[19].classes.has("summary-clickable"), false);
  h.handlers["td.warnC-control"].call(h.cells[19]);
  assert.equal(h.modal.shown, false);
});

for (const [index, selector, name] of [
  [34, "td.computer51Deg", "computer51Deg"],
  [35, "td.loudspeakerSurvey", "loudspeakerSurvey"],
  [36, "td.microphoneSurvey", "microphoneSurvey"],
  [40, "td.comment", "comment"],
]) {
  test(`${name} uses the shared detail guard for cursor and expansion`, () => {
    const h = warningClickHarness("");
    h.rowData[index] = "details";
    h.redraw();
    assert.equal(h.cells[index].classes.has("summary-clickable"), true);
    h.handlers[selector].call(h.cells[index]);
    assert.equal(h.child.shown, true);
    h.child.shown = false;
    h.child.html = "";
    h.rowData[index] = "  ";
    h.redraw();
    assert.equal(h.cells[index].classes.has("summary-clickable"), false);
    h.handlers[selector].call(h.cells[index]);
    assert.equal(h.child.shown, false);
  });
}

test("unmetNeeds and longTaskSec use content-aware cursor and click guards", () => {
  const h = warningClickHarness("", { 17: "unmetNeeds", 20: "longTaskSec" });
  h.rowData[17] = "_needMemoryGB";
  h.rowData[20] = "1.2, 3.4";
  h.redraw();
  assert.equal(h.cells[17].classes.has("summary-clickable"), true);
  assert.equal(h.cells[20].classes.has("summary-clickable"), true);
  h.handlers["tbody td"].call(h.cells[17]);
  assert.equal(h.modal.title, "unmetNeeds");
  h.modal.shown = false;
  h.rowData[17] = "  ";
  h.redraw();
  assert.equal(h.cells[17].classes.has("summary-clickable"), false);
  h.handlers["tbody td"].call(h.cells[17]);
  assert.equal(h.modal.shown, false);
  h.handlers["tbody td"].call(h.cells[20]);
  assert.equal(h.modal.title, "longTaskSec");
});

test("info columns point when any included field has detail, never when all are empty", () => {
  const h = warningClickHarness("");
  h.rowData[3] = "Prolific ID";
  h.redraw();
  for (const index of [2, 3, 4])
    assert.equal(h.cells[index].classes.has("summary-clickable"), true);
  for (const index of [2, 3, 4]) h.rowData[index] = " ";
  h.redraw();
  for (const index of [2, 3, 4])
    assert.equal(h.cells[index].classes.has("summary-clickable"), false);
  h.handlers["td.information-control1"].call(h.cells[2]);
  assert.equal(h.child.shown, false);
});

test("compatibilityNotMet remains nonclickable in the Error column", () => {
  const h = warningClickHarness("compatibilityNotMet");
  h.redraw();
  assert.equal(h.cells[18].classes.has("summary-clickable"), false);
  h.handlers["td.errorC-control"].call(h.cells[18]);
  assert.equal(h.modal.shown, false);
});

test("checked-in Warning explanations bootstrap the app before Sheet creation", () => {
  const csv = read("data/warning_explanations.csv");
  assert.match(csv, /^name,explanation\r?\n/);
  assert.match(csv, /tabHiddenAt:/);
  assert.match(csv, /quitPsychoJS re-entry after termination ignored;/);
});

test("Camera cell summarizes pending, policy exclusion, and successful selection", () => {
  const window = loadSummaryTable();
  const pending = window.formatCameraAttemptCellDisplay(
    JSON.stringify({ phase: "permission", outcome: null }),
  );
  assert.match(pending, /pending: permission/);
  assert.match(pending, /cameraAttempt-has-detail/);

  const external = window.formatCameraAttemptCellDisplay(
    JSON.stringify({
      phase: "completed",
      outcome: { type: "unavailable", reason: "external-only" },
    }),
  );
  assert.match(external, /external-only/);

  const selected = window.formatCameraAttemptCellDisplay(
    JSON.stringify({
      phase: "completed",
      selectedCamera: { name: "HP True Vision", class: "built-in" },
      outcome: { type: "selected", reason: null },
    }),
  );
  assert.match(selected, /selected: HP True Vision/);
  assert.equal(window.formatCameraAttemptCellDisplay(""), "");
  assert.doesNotThrow(() =>
    window.formatCameraAttemptCellDisplay("not valid JSON"),
  );
  assert.doesNotMatch(
    window.formatCameraAttemptCellDisplay('<img src=x onerror="alert(1)">'),
    /<img/,
  );
});

test("Camera modal shows readable details, retry history, and escaped labels", () => {
  const h = warningClickHarness("", { 41: "cameraAttempt" });
  h.rowData[41] = JSON.stringify({
    phase: "completed",
    permission: "granted",
    cameras: [
      {
        name: "Logitech <img src=x onerror=alert(1)>",
        class: "external",
      },
    ],
    eligibleCameras: [],
    selectedCamera: null,
    unavailableReason: "external-only",
    outcome: { type: "unavailable", reason: "external-only" },
    previousOutcomes: [{ type: "failed", reason: "permission-denied" }],
    timings: { cameraFindSec: 4.2 },
    events: [{ at: "2026-10-08T00:00:00Z", type: "camera-unavailable" }],
  });
  h.redraw();
  assert.equal(h.cells[41].classes.has("summary-clickable"), true);
  h.handlers["tbody td"].call(h.cells[41]);
  assert.equal(h.modal.title, "Camera attempt");
  assert.equal(h.modal.shown, true);
  assert.match(h.modal.body, /external-only/);
  assert.match(h.modal.body, /permission-denied/);
  assert.match(h.modal.body, /cameraFindSec/);
  assert.match(h.modal.body, /Raw JSON/);
  assert.doesNotMatch(h.modal.body, /<img src=x/);
  assert.match(h.modal.body, /Logitech &lt;img/);
});

test("Camera cell is inert for old archives and missing details", () => {
  const h = warningClickHarness("", { 41: "cameraAttempt" });
  h.rowData[41] = "  ";
  h.redraw();
  assert.equal(h.cells[41].classes.has("summary-clickable"), false);
  h.handlers["tbody td"].call(h.cells[41]);
  assert.equal(h.modal.shown, false);
});

test("versioned RC fixture renders as a pending Camera attempt", () => {
  const window = loadSummaryTable();
  const csv = read("../remote-calibrator/test/fixtures/camera-attempt-v1.csv");
  const json = csv.match(/"(\{.*\})"\s*$/)?.[1].replaceAll('""', '"');
  const attempt = JSON.parse(json);
  const display = window.formatCameraAttemptCellDisplay(
    JSON.stringify(attempt),
  );
  assert.match(display, /pending: permission/);
  assert.equal(attempt.version, 1);
  assert.equal(attempt.cameras[0].name, "HP True Vision FHD Camera");
});

test("Existing external search is reapplied when the Sessions table initializes", () => {
  const h = warningClickHarness("", {}, "6acf76");
  assert.deepEqual(h.searchCalls, ["6acf76"]);
  assert.equal(h.drawCount(), 1);
});

test("Prolific primary attempt arrow expands and collapses child attempts", () => {
  const h = warningClickHarness("", { 41: "Attempt children" });
  h.rowData[4] = "SpicyY";
  h.rowData[41] =
    '<tr class="attempt-child-row"><td>KindSi</td></tr>';
  const rendered = h.window.renderAttemptPrimaryCell(
    "SpicyY",
    "display",
    h.rowData,
    41,
  );
  assert.match(rendered, /attempt-expander/);
  const event = { preventDefault() {}, stopPropagation() {} };
  h.handlers["button.attempt-expander"].call(h.cells[4], event);
  assert.equal(h.child.shown, true);
  assert.equal(h.child.html[0].nodeName, "tr");
  assert.match(h.child.html[0].outerHTML, /KindSi/);
  assert.doesNotMatch(h.child.html[0].outerHTML, /<table|<th/);
  assert.equal(h.cells[4].__text, "▼");
  h.handlers["button.attempt-expander"].call(h.cells[4], event);
  assert.equal(h.child.shown, false);
  assert.equal(h.cells[4].__text, "▶");

  h.rowData[41] = "";
  assert.doesNotMatch(
    h.window.renderAttemptPrimaryCell("SpicyY", "display", h.rowData, 41),
    /attempt-expander/,
  );
});

test("Attempt disclosure and session ID share a nonwrapping inline container", () => {
  const h = warningClickHarness("", { 41: "Attempt children" });
  h.rowData[41] = '<tr class="attempt-child-row"><td>KindSi</td></tr>';
  const rendered = h.window.renderAttemptPrimaryCell(
    "SpicyYellowPasta895",
    "display",
    h.rowData,
    41,
  );
  assert.match(
    rendered,
    /^<span class="attempt-primary-cell"><button type="button" class="attempt-expander"/,
  );
  assert.match(
    read("www/ui.css"),
    /\.attempt-primary-cell\s*\{[^}]*display:\s*inline-flex;[^}]*white-space:\s*nowrap;/s,
  );
  assert.match(
    read("www/ui.css"),
    /tbody td\.information-control3\s*\{[^}]*box-sizing:\s*border-box;[^}]*min-width:\s*100px;/s,
  );
});

test("Narrow windows use full-width, aligned tab rows that fit", () => {
  const css = read("www/ui.css");
  assert.match(css, /\.navbar \.navbar-nav\s*\{[^}]*display:\s*grid;/s);
  assert.match(css, /\.navbar \.navbar-nav\s*\{[^}]*justify-content:\s*space-between;/s);
  assert.match(css, /\.navbar \.navbar-nav\s*\{[^}]*width:\s*100%;/s);
  assert.match(css, /\.navbar \.navbar-nav > li\s*\{[^}]*float:\s*none;/s);
  assert.match(css, /\.navbar \.navbar-nav > li > a\s*\{[^}]*white-space:\s*nowrap;/s);
  assert.match(css, /\.navbar \.navbar-nav\s*\{[^}]*margin-left:\s*0;/s);
  // Measured content fits with bold width reserved: two rows down to 474px,
  // three down to 320px.
  assert.match(css, /@media \(min-width: 320px\)[^}]*\{[^}]*repeat\(4, max-content\)/s);
  assert.match(css, /@media \(min-width: 474px\)[^}]*\{[^}]*repeat\(6, max-content\)/s);
  assert.match(css, /@media \(min-width: 1000px\)[^}]*\{[^}]*repeat\(12, max-content\)/s);
  // Grid items: Bootstrap's .nav clearfix pseudo-elements would occupy a cell,
  // and Shiny's unlabelled first tab would indent every row after the first.
  assert.match(css, /\.navbar \.navbar-nav::before,[\s\S]*content:\s*none;/);
  assert.match(css, /\.navbar \.navbar-nav > li:has\(> a:empty\)\s*\{\s*display:\s*none;/);
  // Narrow tabs save space with padding, never a smaller font.
  assert.doesNotMatch(css, /\.navbar \.navbar-nav[^{]*\{[^}]*font-size:/s);
  assert.match(css, /\.navbar \.navbar-nav > li > a\s*\{[^}]*padding-left:\s*8px;/s);
  assert.match(css, /@media \(min-width: 768px\)[\s\S]*padding-left:\s*15px;/);
});

test("Nav bold hover reserves its width and has no background effect", () => {
  const css = read("www/ui.css");
  const hover = css.match(
    /\.navbar \.navbar-nav > li > a:hover,\s*\.navbar \.navbar-nav > li > a:focus-visible\s*\{([^}]*)\}/,
  );
  assert.ok(hover, "shared hover/focus rule");
  assert.match(hover[1], /font-weight:\s*700;/);
  assert.doesNotMatch(hover[1], /background|text-shadow|border-radius|color:/);
  // A zero-height bold copy reserves each label's width before hover, so the
  // max-content grid tracks do not resize when the real glyphs become bold.
  const reserve = css.match(
    /\.navbar \.navbar-nav > li > a::before\s*\{([^}]*)\}/,
  );
  assert.ok(reserve, "hidden bold-width reservation");
  assert.match(reserve[1], /content:\s*attr\(data-value\);/);
  assert.match(reserve[1], /height:\s*0;/);
  assert.match(reserve[1], /visibility:\s*hidden;/);
  assert.match(reserve[1], /font-weight:\s*700;/);
  assert.match(css, /a\[data-value="Anova"\]::before\s*\{[^}]*content:\s*"ANOVA";/s);
  assert.match(css, /\.navbar \.navbar-nav > li > a:focus-visible\s*\{[^}]*outline:/s);
});

test("The default app title is present in the initial HTML", () => {
  const ui = read("ui.R");
  // textOutput starts empty and otherwise waits for the Shiny websocket round
  // trip before showing this completely static default.
  assert.match(
    ui,
    /htmltools::tagAppendChild\(\s*textOutput\("app_title"\),\s*"EasyEyes Analyze"\s*\)/s,
  );
  // Keep the server renderer used to show the experiment name after upload.
  assert.match(read("server.R"), /output\$app_title <- renderText\(/);
});

test("Sessions grouping checkbox defaults ON and is right aligned", () => {
  const server = read("server.R");
  const ui = read("R/ui/session.R");
  const css = read("www/ui.css");
  assert.match(server, /grouped <- isTRUE\(input\$groupByProlificSession\)/);
  assert.match(server, /primary_sessions_per_submission\(summary\)/);
  assert.match(server, /all_attempts = if \(grouped\) summary_table\(\) else NULL/);
  assert.match(server, /label_non_primary_attempts\(summary\)/);
  assert.match(server, /write.xlsx\(label_non_primary_attempts\(summary_table\(\)\)/);
  assert.match(server, /data = label_non_primary_attempts\(summary_table\(\)\)/);
  assert.match(server, /instruction = instruction_export/);
  const report = read("dev/reports/error_report.Rmd");
  assert.match(report, /params\$instruction/);
  assert.doesNotMatch(report, /`r instruction`/);
  assert.match(css, /\.sessions-toolbar\s*\{[^}]*display:\s*flex;/);
  assert.match(css, /\.sessions-toolbar\s*\{[^}]*flex-wrap:\s*nowrap;/);
  assert.match(css, /\.sessions-toolbar-downloads\s*\{[^}]*white-space:\s*nowrap;/);
  assert.match(css, /\.sessions-toolbar-search\s*\{[^}]*flex:\s*1 1 auto;/);
  assert.match(css, /\.sessions-toolbar-search\s*\{[^}]*min-width:\s*45px;/);
  assert.match(css, /\.sessions-toolbar-search\s*\{[^}]*max-width:\s*300px;/);
  assert.match(ui, /class = "sessions-toolbar"/);
  assert.match(ui, /class = "sessions-toolbar-downloads"/);
  assert.match(ui, /class = "sessions-toolbar-search"/);
  assert.doesNotMatch(ui, /margin-left:\s*100px/);
  assert.match(ui, /"groupByProlificSession"/);
  assert.match(ui, /"Group by"/);
  assert.match(ui, /"Pavlovia"/);
  assert.match(ui, /"Prolific"/);
  assert.match(ui, /value = TRUE/);
  assert.match(ui, /class = "group-attempts-toggle"/);
  assert.match(css, /\.group-attempts-toggle\s*\{[^}]*justify-content:\s*flex-end;/);
  assert.match(css, /\.group-attempts-toggle\s*\{[^}]*flex-wrap:\s*nowrap;/);
  assert.match(css, /\.group-attempts-toggle\s*\{[^}]*white-space:\s*nowrap;/);
  assert.match(css, /\.group-attempts-toggle\s*\{[^}]*max-width:\s*100%;/);
  assert.match(css, /\.group-attempts-toggle\s*\{[^}]*margin-right:\s*15px;/);
  assert.match(css, /\.group-attempts-toggle \.shiny-input-container\s*\{[^}]*width:\s*auto;/);
  assert.match(css, /\.group-attempts-toggle \.checkbox\s*\{[^}]*width:\s*auto;/);
  assert.match(css, /\.group-attempts-toggle \.checkbox label\s*\{[^}]*padding-left:\s*0;/);
  assert.match(css, /\.group-attempts-toggle \.checkbox input\[type="checkbox"\]\s*\{[^}]*margin:\s*0;/);
  assert.doesNotMatch(ui, /textOutput\("instruction"\)/);
  assert.doesNotMatch(server, /input\$showAllAttempts/);
});

test("R camera aggregation takes the latest snapshot and appends one column", () => {
  const src = read("R/report/summary_table.R");
  assert.match(src, /camera_attempt_chunks/);
  assert.match(src, /last_nonempty_string\(cameraAttemptJSON\)/);
  assert.match(src, /left_join\(cameraAttempt/);
  assert.match(src, /left_join\(cameraAttempt/);
  // Joined after the early Sessions distinct() — must not be required there
  // (older CSVs have no cameraAttempt column yet); an ifelse guard fills the
  // column when no uploaded CSV had one.
  assert.match(src, /cameraAttempt = ifelse\(is\.na\(cameraAttempt\)/);
  // The pre-join distinct must not list cameraAttempt — it runs before the
  // join creates the column; listing it crashed every upload ("Must use
  // existing variables").
  assert.doesNotMatch(src, /snapshotsLink,\s*cameraAttempt/);
  assert.match(read("R/report/prolific.R"), /snapshotsLink,\s*cameraAttempt/);
  assert.match(read("R/report/prolific.R"), /snapshotsLink,\s*cameraAttempt/);
});
