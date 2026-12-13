/**
 * Mirror Shiny's built-in fileInput upload progress (#file_progress)
 * into the EasyEyes shinyalert modal (#file-progress-*).
 *
 * Phases: idle → uploading → waiting_server → reading → processing → done
 *
 * After Reading reaches 100%, the modal switches to an animated
 * "Processing …" state (summary table / thresholds) so the UI does not look
 * frozen at "Reading … 100%". On close we enter "done" (not idle) so a
 * late shiny:inputchanged for `file` cannot reopen Reading at 0%.
 *
 * Display only: titles use a space before "…"; facts under the bar are one
 * per line. R→JS progress payloads are unchanged — formatting is client-side.
 */
(function () {
  // Space + unicode ellipsis (EasyEyes / Plots progress style).
  var ELLIPSIS = " \u2026";

  var state = {
    phase: "idle", // idle | uploading | waiting_server | reading | processing | done
    totalBytes: 0,
    fileCount: 0,
    observer: null,
    rafId: null,
    lastPct: -1,
    pending: null,
    processingDotsTimer: null,
    processingWatchdog: null,
    closeTimer: null
  };

  function clearCloseTimer() {
    if (state.closeTimer) {
      window.clearTimeout(state.closeTimer);
      state.closeTimer = null;
    }
  }

  function clearProcessingWatchdog() {
    if (state.processingWatchdog) {
      window.clearTimeout(state.processingWatchdog);
      state.processingWatchdog = null;
    }
  }

  function isPastReading() {
    return state.phase === "processing" || state.phase === "done";
  }

  function formatBytes(n) {
    if (!isFinite(n) || n < 0) return "";
    if (n < 1024) return Math.round(n) + " B";
    if (n < 1024 * 1024) return (n / 1024).toFixed(1) + " KB";
    if (n < 1024 * 1024 * 1024) {
      return (n / (1024 * 1024)).toFixed(1) + " MB";
    }
    return (n / (1024 * 1024 * 1024)).toFixed(2) + " GB";
  }

  // "2.4 / 11.4 MB" — unit once, from total size.
  function formatBytePair(loaded, total) {
    if (!isFinite(total) || total < 0) return "";
    if (!isFinite(loaded) || loaded < 0) loaded = 0;
    var unit;
    var div;
    var decimals;
    if (total < 1024) {
      unit = "B";
      div = 1;
      decimals = 0;
    } else if (total < 1024 * 1024) {
      unit = "KB";
      div = 1024;
      decimals = 1;
    } else if (total < 1024 * 1024 * 1024) {
      unit = "MB";
      div = 1024 * 1024;
      decimals = 1;
    } else {
      unit = "GB";
      div = 1024 * 1024 * 1024;
      decimals = 2;
    }
    return (
      (loaded / div).toFixed(decimals) +
      " / " +
      (total / div).toFixed(decimals) +
      " " +
      unit
    );
  }

  function basenameOnly(name) {
    return String(name || "").replace(/^.*[\\/]/, "");
  }

  // Truncation ellipsis (no leading space), e.g. ColorRsvp…
  function truncateFileName(name, maxLen) {
    maxLen = maxLen || 28;
    var base = basenameOnly(name);
    if (base.length <= maxLen) return base;
    return base.slice(0, Math.max(1, maxLen - 1)) + "\u2026";
  }

  // In-progress name with spaced ellipsis, e.g. CalmWhite …
  function activityNameLine(name) {
    var base = basenameOnly(name).replace(/\.[^.]+$/, "");
    if (!base) base = basenameOnly(name);
    if (base.length > 28) {
      return base.slice(0, 27) + "\u2026";
    }
    return base + ELLIPSIS;
  }

  function joinDetailLines(lines) {
    if (!lines || !lines.length) return "";
    var out = [];
    for (var i = 0; i < lines.length; i++) {
      var s = String(lines[i] == null ? "" : lines[i]).trim();
      if (s) out.push(s);
    }
    return out.join("\n");
  }

  // Turn R's "Session N of M: file" (or a bare filename) into one fact per line.
  // Always returns a string — never throws.
  function formatReadingDetail(detail) {
    try {
      var raw = detail == null ? "" : String(detail);
      var s = raw.replace(/^\s+|\s+$/g, "");
      if (!s) return "";
      // Drop redundant phase echo (title already says Reading …).
      if (
        /^(reading|waiting|processing)(\s*\u2026|\s*\.{1,3})?$/i.test(s)
      ) {
        return "";
      }
      var m = s.match(/^Session\s+(\d+)\s+of\s+(\d+)\s*:\s*(.+)$/i);
      if (m) {
        return joinDetailLines([
          "Session " + m[1] + " of " + m[2],
          activityNameLine(m[3])
        ]);
      }
      return activityNameLine(s);
    } catch (e) {
      return detail == null ? "" : String(detail);
    }
  }

  function setModalTitle(title) {
    if (!title) return;
    var el =
      document.querySelector(".sweet-alert h2") ||
      document.querySelector(".swal-title") ||
      document.querySelector(".swal2-title");
    if (el) el.textContent = title;
  }

  function setBarIndeterminate(on) {
    var bar = document.getElementById("file-progress-bar");
    var wrap = bar && bar.parentElement;
    if (bar) {
      if (on) {
        bar.classList.add("is-indeterminate");
        bar.style.width = "40%";
      } else {
        bar.classList.remove("is-indeterminate");
      }
    }
    if (wrap) {
      if (on) wrap.classList.add("is-indeterminate");
      else wrap.classList.remove("is-indeterminate");
    }
  }

  function stopProcessingDots() {
    if (state.processingDotsTimer) {
      window.clearInterval(state.processingDotsTimer);
      state.processingDotsTimer = null;
    }
  }

  // Title only — no redundant "Processing …" footnote under the bar.
  // Keep a sentinel interval so the bodyObserver re-entry guard still works.
  function startProcessingDots() {
    stopProcessingDots();
    var detailEl = document.getElementById("file-progress-detail");
    if (detailEl) detailEl.textContent = "";
    setModalTitle("Processing" + ELLIPSIS);
    state.processingDotsTimer = window.setInterval(function () {
      var el = document.getElementById("file-progress-detail");
      if (el && el.textContent) el.textContent = "";
      setModalTitle("Processing" + ELLIPSIS);
    }, 1000);
  }

  function setModalProgress(pct, detail, title) {
    var bar = document.getElementById("file-progress-bar");
    var pctEl = document.getElementById("file-progress-pct");
    var detailEl = document.getElementById("file-progress-detail");

    if (!bar && !detailEl) {
      state.pending = { pct: pct, detail: detail, title: title };
      return false;
    }
    state.pending = null;

    if (typeof pct === "number" && isFinite(pct)) {
      pct = Math.max(0, Math.min(100, pct));
      if (bar && !bar.classList.contains("is-indeterminate")) {
        bar.style.width = pct + "%";
      }
      if (pctEl) {
        if (state.phase === "processing") {
          pctEl.innerText = "";
        } else {
          pctEl.innerText = Math.round(pct) + "%";
        }
      }
    }
    // detail must remain a string (possibly with \n). Do not change phase logic.
    if (detailEl && typeof detail === "string" && state.phase !== "processing") {
      detailEl.textContent = detail;
    }
    if (title && state.phase !== "processing") setModalTitle(title);
    return true;
  }

  function flushPending() {
    if (!state.pending) return;
    var p = state.pending;
    setModalProgress(p.pct, p.detail, p.title);
  }

  function shinyProgressBar() {
    return document.querySelector(
      "#file_progress.shiny-file-input-progress .progress-bar"
    );
  }

  function shinyProgressActive() {
    var box = document.querySelector(
      "#file_progress.shiny-file-input-progress"
    );
    return !!(box && box.classList.contains("active"));
  }

  function readShinyUploadPct() {
    var bar = shinyProgressBar();
    if (!bar) return null;
    var width = bar.style.width || "";
    var pct = parseFloat(width);
    if (!isFinite(pct)) {
      var parent = bar.parentElement;
      if (parent) {
        var parentW = parent.getBoundingClientRect().width;
        var barW = bar.getBoundingClientRect().width;
        if (parentW > 0) pct = (barW / parentW) * 100;
      }
    }
    if (!isFinite(pct)) return null;
    return {
      pct: pct,
      fileName: (bar.textContent || "").trim()
    };
  }

  function buildUploadDetail(pct, fileName) {
    var lines = [];
    if (state.fileCount > 0) {
      lines.push(state.fileCount === 1 ? "1 file" : state.fileCount + " files");
    }
    if (state.totalBytes > 0 && isFinite(pct)) {
      var loaded = (pct / 100) * state.totalBytes;
      lines.push(formatBytePair(loaded, state.totalBytes));
    }
    if (fileName) lines.push(truncateFileName(fileName));
    return joinDetailLines(lines);
  }

  function enterProcessing() {
    if (state.phase === "done") return;
    clearProcessingWatchdog();
    if (state.phase === "processing") {
      setBarIndeterminate(true);
      if (!state.processingDotsTimer) startProcessingDots();
      return;
    }
    state.phase = "processing";
    stopWatchingUpload();
    setBarIndeterminate(true);
    var pctEl = document.getElementById("file-progress-pct");
    if (pctEl) pctEl.innerText = "";
    setModalTitle("Processing" + ELLIPSIS);
    startProcessingDots();
  }

  function markWaitingForServer() {
    if (
      state.phase === "reading" ||
      state.phase === "processing" ||
      state.phase === "done" ||
      state.phase === "waiting_server"
    ) {
      return;
    }
    state.phase = "waiting_server";
    stopWatchingUpload();
    setBarIndeterminate(false);
    setModalProgress(100, "Waiting" + ELLIPSIS, "Reading" + ELLIPSIS);
  }

  function dismissUploadProgressAlert() {
    // shinyalert owns the modal via SwalService — plain swal.close() is a no-op
    // for those instances and left the UI stuck on Processing after the table
    // rendered. Mirror shinyalert.closeAlert / closeAlert() from R.
    if (!document.getElementById("file-progress-bar")) return;
    try {
      if (
        typeof shinyalert !== "undefined" &&
        shinyalert.instances &&
        shinyalert.instances.length &&
        typeof swalService !== "undefined" &&
        typeof swalService.closeAndFireCallback === "function"
      ) {
        while (
          shinyalert.instances.length > 0 &&
          document.getElementById("file-progress-bar")
        ) {
          var item = shinyalert.instances.shift();
          swalService.closeAndFireCallback(item.swal_id, false);
        }
        return;
      }
    } catch (e) {}
    try {
      if (typeof swal !== "undefined" && typeof swal.close === "function") {
        swal.close();
      }
    } catch (e2) {}
  }

  function finishAndClose() {
    clearCloseTimer();
    clearProcessingWatchdog();
    stopWatchingUpload();
    stopProcessingDots();
    setBarIndeterminate(false);
    state.phase = "done";
    state.pending = null;
    dismissUploadProgressAlert();
  }

  function syncFromShinyBar() {
    if (
      state.phase === "reading" ||
      state.phase === "waiting_server" ||
      state.phase === "processing" ||
      state.phase === "done"
    ) {
      return;
    }
    var info = readShinyUploadPct();
    if (!info) return;
    if (info.pct <= 0 && state.totalBytes <= 0 && !shinyProgressActive()) {
      return;
    }

    state.phase = "uploading";

    // Shiny's FileUploader calls onProgress(file, 0) at the start of EVERY
    // file, which sets the native bar to 0% even when earlier files already
    // finished. Ignore that regression so the modal doesn't jump around.
    if (
      state.lastPct > 1 &&
      info.pct < state.lastPct - 1 &&
      info.pct < 5
    ) {
      setModalProgress(
        state.lastPct,
        buildUploadDetail(state.lastPct, info.fileName),
        "Uploading" + ELLIPSIS
      );
      return;
    }

    var pct = info.pct;
    if (pct < state.lastPct) {
      pct = state.lastPct;
    }

    if (pct >= 99.5 && !shinyProgressActive()) {
      state.lastPct = 100;
      markWaitingForServer();
      return;
    }

    if (Math.abs(pct - state.lastPct) < 0.05 && pct < 99.5) return;
    state.lastPct = pct;
    setModalProgress(
      pct,
      buildUploadDetail(pct, info.fileName),
      "Uploading" + ELLIPSIS
    );
  }

  function startWatchingUpload() {
    stopWatchingUpload();
    var bar = shinyProgressBar();
    if (bar && typeof MutationObserver !== "undefined") {
      state.observer = new MutationObserver(function () {
        syncFromShinyBar();
      });
      state.observer.observe(bar, {
        attributes: true,
        attributeFilter: ["style", "class"],
        childList: true,
        characterData: true,
        subtree: true
      });
      var box = document.querySelector(
        "#file_progress.shiny-file-input-progress"
      );
      if (box) {
        state.observer.observe(box, {
          attributes: true,
          attributeFilter: ["class", "style"]
        });
      }
    }
    (function tick() {
      syncFromShinyBar();
      if (state.phase === "uploading" || state.phase === "idle") {
        state.rafId = window.setTimeout(tick, 100);
      }
    })();
  }

  function stopWatchingUpload() {
    if (state.observer) {
      state.observer.disconnect();
      state.observer = null;
    }
    if (state.rafId) {
      window.clearTimeout(state.rafId);
      state.rafId = null;
    }
  }

  function onFilesChosen(fileList) {
    var files = fileList || [];
    var total = 0;
    for (var i = 0; i < files.length; i++) {
      total += files[i].size || 0;
    }
    clearCloseTimer();
    clearProcessingWatchdog();
    state.phase = "uploading";
    state.totalBytes = total;
    state.fileCount = files.length;
    state.lastPct = -1;
    state.pending = null;
    stopProcessingDots();
    setBarIndeterminate(false);
    setModalProgress(
      0,
      buildUploadDetail(0, files.length ? files[0].name : ""),
      "Uploading" + ELLIPSIS
    );
    startWatchingUpload();
  }

  window.EasyEyesFileProgress = {
    setReading: function (pct, detail) {
      // Never regress from Processing/Done back to Reading (stale R messages
      // or a re-fired file inputchanged after close used to stick at 0%).
      if (isPastReading()) return;

      // Post-read / late merge: switch to animated Processing … so the UI is
      // not stuck on "Reading … 100%" while R builds the Sessions table
      // (that work often runs before the next message can flush).
      // Match against the RAW R detail string — same as before the UI restyle.
      if (
        (typeof pct === "number" && pct >= 99.5) ||
        (typeof detail === "string" && /processing|merging/i.test(detail))
      ) {
        enterProcessing();
        return;
      }
      state.phase = "reading";
      stopWatchingUpload();
      stopProcessingDots();
      setBarIndeterminate(false);
      setModalProgress(
        pct,
        formatReadingDetail(detail),
        "Reading" + ELLIPSIS
      );
      // If R goes quiet near the end of reading, still show Processing …
      // rather than a frozen "Reading … 95%".
      if (typeof pct === "number" && pct >= 85) {
        clearProcessingWatchdog();
        state.processingWatchdog = window.setTimeout(function () {
          if (state.phase === "reading") enterProcessing();
        }, 1500);
      }
    },
    setProcessing: function (detail) {
      if (state.phase === "done") return;
      enterProcessing();
      // Do not put a "Processing …" footnote under the bar — title is enough.
    },
    setUploading: function (pct, detail) {
      if (state.phase === "done") return;
      state.phase = "uploading";
      stopProcessingDots();
      setBarIndeterminate(false);
      // detail may already be a multiline string from compressBeforeUpload.
      var text =
        typeof detail === "string"
          ? detail
          : detail == null
            ? ""
            : String(detail);
      setModalProgress(pct, text, "Uploading" + ELLIPSIS);
    },
    markWaitingForServer: markWaitingForServer,
    finish: finishAndClose,
    reset: function () {
      // Prefer finish() on successful upload close. reset() is kept for
      // compatibility; treat it as "done" so we do not re-enter Reading.
      clearCloseTimer();
      clearProcessingWatchdog();
      state.phase = "done";
      state.totalBytes = 0;
      state.fileCount = 0;
      state.lastPct = -1;
      state.pending = null;
      stopWatchingUpload();
      stopProcessingDots();
      setBarIndeterminate(false);
    },
    getPhase: function () {
      return state.phase;
    }
  };

  function bindFileInput() {
    var input = document.getElementById("file");
    if (!input) return false;
    if (input.dataset.easyeyesUploadBound === "1") return true;
    input.dataset.easyeyesUploadBound = "1";

    // Capture phase so we can compress BEFORE Shiny's uploader runs.
    input.addEventListener(
      "change",
      function (event) {
        var el = this;
        if (!el.files || el.files.length === 0) return;

        // Second change after we assigned a compressed File — let Shiny run.
        if (el.dataset.easyeyesPrecompressed === "1") {
          onFilesChosen(el.files);
          return;
        }

        event.stopImmediatePropagation();
        event.preventDefault();

        var files = el.files;
        var runUploadAsIs = function () {
          el.dataset.easyeyesPrecompressed = "1";
          el.dispatchEvent(new Event("change", { bubbles: true }));
          window.setTimeout(function () {
            delete el.dataset.easyeyesPrecompressed;
          }, 0);
        };

        if (
          !window.EasyEyesCompressUpload ||
          !EasyEyesCompressUpload.maybeCompressBeforeUpload
        ) {
          onFilesChosen(files);
          runUploadAsIs();
          return;
        }

        EasyEyesCompressUpload.maybeCompressBeforeUpload(el, files).then(
          function (handled) {
            if (handled) {
              return;
            }
            onFilesChosen(files);
            runUploadAsIs();
          }
        );
      },
      true
    );
    return true;
  }

  function ready(fn) {
    if (document.readyState === "loading") {
      document.addEventListener("DOMContentLoaded", fn);
    } else {
      fn();
    }
  }

  ready(function () {
    if (!bindFileInput()) {
      var tries = 0;
      var timer = window.setInterval(function () {
        tries += 1;
        if (bindFileInput() || tries > 50) {
          window.clearInterval(timer);
        }
      }, 100);
    }

    if (typeof MutationObserver !== "undefined") {
      var modalSeen = false;
      var bodyObserver = new MutationObserver(function () {
        if (!document.getElementById("file-progress-bar")) {
          modalSeen = false;
          return;
        }
        flushPending();
        if (state.phase === "processing") {
          setBarIndeterminate(true);
          if (!state.processingDotsTimer) startProcessingDots();
        }
        if (modalSeen) return;
        modalSeen = true;
        // Do not revive upload UI after a finished cycle (phase === "done").
        if (state.phase === "done") return;
        var input = document.getElementById("file");
        if (
          input &&
          input.files &&
          input.files.length > 0 &&
          (state.phase === "idle" || state.phase === "uploading")
        ) {
          if (state.phase === "idle") {
            onFilesChosen(input.files);
          } else {
            startWatchingUpload();
            syncFromShinyBar();
            flushPending();
          }
        } else if (
          state.phase !== "reading" &&
          state.phase !== "processing" &&
          state.phase !== "waiting_server"
        ) {
          startWatchingUpload();
          syncFromShinyBar();
          flushPending();
        }
      });
      bodyObserver.observe(document.body, {
        childList: true,
        subtree: true
      });
    }

    if (window.jQuery) {
      $(document).on("shiny:inputchanged", function (event) {
        if (event.name !== "file") return;
        if (!event.value) return;
        // Only bridge into Reading from upload/idle — never after Processing
        // or Done (that caused Reading stuck at 0% with the table already up).
        if (
          state.phase === "reading" ||
          state.phase === "processing" ||
          state.phase === "done" ||
          state.phase === "waiting_server"
        ) {
          return;
        }
        markWaitingForServer();
        window.EasyEyesFileProgress.setReading(0, "Reading...");
      });

      // Safety net: if Sessions output arrives while the modal is still open,
      // dismiss it (covers a missed close message).
      $(document).on("shiny:value", function (event) {
        if (!event || event.name !== "ex1") return;
        if (state.phase !== "processing" && state.phase !== "reading") return;
        window.setTimeout(function () {
          if (state.phase === "processing" || state.phase === "reading") {
            finishAndClose();
          }
        }, 200);
      });
    }
  });
})();
