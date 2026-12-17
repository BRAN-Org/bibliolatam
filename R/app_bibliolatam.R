#' Internal Datawrapper-Inspired Scientific Workbench CSS
#'
#' Implements a sober, high-density Swiss analytical design system inspired by
#' Datawrapper, Zotero, and OpenRefine: flush 1px continuous pane borders, 2px
#' sharp control radii, horizontal 2-column property rows (28px uniform height),
#' single functional cerulean accent (#1d81a2), tabular monospace numerals, and
#' full light/dark theme parity without decorative SaaS badges or AI visual cliches.
#'
#' @return A `shiny::tags$style` tag.
#' @noRd
bran_design_css <- function() {
  shiny::tags$style(shiny::HTML(
    ":root {
       --dw-zoom: 1;
       --bg: #ffffff;
       --bg-subtle: #f1f4f7;
       --surface-soft: #f5f7f9;
       --rail-pill: #e9edf2;
       --card: #ffffff;
       --text-primary: #111827;
       --text-body: #1f2937;
       --text-muted: #4b5563;
       --text-faint: #6b7280;
       --border: #cfd6de;
       --border-strong: #9ca7b4;
       --dw-accent: #1d81a2;
       --dw-accent-hover: #15627c;
       --dw-accent-soft: rgba(29, 129, 162, 0.10);
       --toc-accent: #1d81a2;
       --warn-accent: #b45309;
       --danger-accent: #b91c1c;
       --hl-bg: rgba(29, 129, 162, 0.14);
       --hl-underline: #1d81a2;
       --font-sans: \"Inter\", \"Roboto\", -apple-system, BlinkMacSystemFont, \"Segoe UI\", Helvetica, Arial, sans-serif;
       --font-mono: \"JetBrains Mono\", \"SF Mono\", ui-monospace, Menlo, Monaco, Consolas, monospace;
       --radius-sm: 2px;
       --radius-md: 2px;
       --radius-lg: 3px;
     }
     [data-theme=\"dark\"] {
       --bg: #121417;
       --bg-subtle: #1a1d22;
       --surface-soft: #171a1f;
       --rail-pill: #22262e;
       --card: #14171b;
       --text-primary: #f3f4f6;
       --text-body: #e5e7eb;
       --text-muted: #a1a9b3;
       --text-faint: #7b8490;
       --border: #2a2f37;
       --border-strong: #434b59;
       --dw-accent: #38bdf8;
       --dw-accent-hover: #0284c7;
       --dw-accent-soft: rgba(56, 189, 248, 0.14);
       --toc-accent: #38bdf8;
       --warn-accent: #f59e0b;
       --danger-accent: #ef4444;
       --hl-bg: rgba(56, 189, 248, 0.16);
       --hl-underline: #38bdf8;
     }
     *, *::before, *::after {
       box-sizing: border-box;
     }
     html {
       margin: 0;
       padding: 0;
       font-size: calc(14px * var(--dw-zoom, 1)) !important;
     }
     body {
       margin: 0;
       padding: 0;
       overflow-x: clip;
       background-color: var(--bg) !important;
       color: var(--text-body) !important;
       font-family: var(--font-sans);
       font-size: 0.96rem;
       line-height: 1.48;
       -webkit-font-smoothing: antialiased;
       -moz-osx-font-smoothing: grayscale;
     }
     .container-fluid {
       padding: 0 !important;
       margin: 0 !important;
       width: 100% !important;
     }
     .tabular {
       font-variant-numeric: tabular-nums;
     }
     .btn-reset {
       background: none;
       border: none;
       padding: 0;
       font: inherit;
       color: inherit;
       cursor: pointer;
     }

     /* =====================================================================
        Top 42px Scientific Instrument Bar & Datawrapper Linear Stepper
        ===================================================================== */
     .dw-shell {
       min-height: 100vh;
       display: flex;
       flex-direction: column;
       width: 100%;
       background: var(--bg);
     }
     .dw-topbar {
       height: 42px;
       flex-shrink: 0;
       padding: 0 10px;
       border-bottom: 1px solid var(--border);
       background: var(--card);
       display: flex;
       align-items: center;
       justify-content: space-between;
       gap: 6px;
       position: sticky;
       top: 0;
       z-index: 50;
       user-select: none;
     }
     .dw-brand {
       display: flex;
       align-items: center;
       gap: 7px;
       min-width: 0;
       flex-shrink: 0;
     }
     .dw-brand-name {
       font-weight: 700;
       font-size: 13.5px;
       letter-spacing: -0.01em;
       color: var(--text-primary);
     }
     .dw-brand-ver {
       font-family: var(--font-mono);
       font-size: 11px;
       color: var(--text-muted);
     }
     .dw-vsep {
       width: 1px;
       height: 14px;
       background: var(--border);
       flex-shrink: 0;
     }
     .dw-stepper {
       display: flex;
       align-items: center;
       height: 100%;
       overflow-x: auto;
       scrollbar-width: none;
     }
     .dw-stepper::-webkit-scrollbar { display: none; }
     .dw-step-btn {
       height: 100%;
       padding: 0 9px;
       display: inline-flex;
       align-items: center;
       gap: 4px;
       font-family: var(--font-sans);
       font-size: 12px;
       font-weight: 500;
       color: var(--text-muted);
       background: transparent;
       border: none;
       border-bottom: 2px solid transparent;
       cursor: pointer;
       white-space: nowrap;
       transition: color 0.12s ease, border-color 0.12s ease;
     }
     .dw-step-btn:hover {
       color: var(--text-primary);
     }
     .dw-step-btn.active {
       color: var(--dw-accent);
       border-bottom-color: var(--dw-accent);
       font-weight: 600;
     }
     .dw-step-num {
       font-family: var(--font-mono);
       font-size: 11px;
       font-variant-numeric: tabular-nums;
     }
     .dw-step-count {
       font-family: var(--font-mono);
       font-size: 10.5px;
       padding: 0 5px;
       line-height: 17px;
       border: 1px solid var(--border);
       background: var(--surface-soft);
       color: var(--text-primary);
       border-radius: 2px;
       font-variant-numeric: tabular-nums;
     }
     .dw-topbar-right {
       display: flex;
       align-items: center;
       gap: 5px;
       flex-shrink: 0;
     }
     .dw-util-btn {
       height: 28px;
       padding: 0 7px;
       border: 1px solid var(--border);
       border-radius: 2px;
       background: var(--bg);
       color: var(--text-body);
       font-family: var(--font-mono);
       font-size: 11px;
       display: inline-flex;
       align-items: center;
       gap: 5px;
       cursor: pointer;
       white-space: nowrap;
     }
     .dw-util-btn:hover,
     .dw-util-btn.active {
       background: var(--surface-soft);
       border-color: var(--border-strong);
       color: var(--text-primary);
     }
     .dw-lang-seg {
       display: inline-flex;
       height: 28px;
       border: 1px solid var(--border);
       border-radius: 2px;
       overflow: hidden;
     }
     .dw-lang-btn {
       height: 100%;
       padding: 0 7px;
       border: none;
       border-left: 1px solid var(--border);
       background: var(--bg);
       color: var(--text-muted);
       font-family: var(--font-mono);
       font-size: 10.5px;
       font-weight: 500;
       cursor: pointer;
     }
     #dwFontReset {
       min-width: 36px;
       text-align: center;
     }
     .dw-lang-btn:first-child { border-left: none; }
     .dw-lang-btn:hover { color: var(--text-primary); background: var(--surface-soft); }
     .dw-lang-btn.active {
       background: var(--dw-accent);
       color: #ffffff;
       font-weight: 600;
     }
     .icon-moon { display: none !important; }
     [data-theme=\"dark\"] .icon-sun { display: none !important; }
     [data-theme=\"dark\"] .icon-moon { display: block !important; }

     /* =====================================================================
        Viewport-Locked Resizable & Minimizable 3-Pane Workbench
        ===================================================================== */
     .dw-main-canvas {
       flex: 1;
       width: 100%;
       min-width: 0;
     }
     .tab-panel { display: none; }
     .tab-panel.active { display: block; }

     .dw-workbench-grid {
       display: flex;
       width: 100%;
       height: calc(100vh - 42px);
       overflow: hidden;
       border-bottom: 1px solid var(--border);
       --left-w: 310px;
       --right-w: 375px;
     }
     .dw-left-pane {
       width: var(--left-w);
       min-width: 220px;
       max-width: 520px;
       flex-shrink: 0;
       height: 100%;
       background: var(--card);
       display: flex;
       flex-direction: column;
       overflow: hidden;
     }
     .dw-left-scroll {
       flex: 1;
       min-height: 0;
       overflow-y: auto;
       overflow-x: hidden;
     }
     .dw-center-pane {
       flex: 1 1 0%;
       min-width: 420px;
       height: 100%;
       background: var(--bg);
       display: flex;
       flex-direction: column;
       overflow: hidden;
     }
     .dw-table-viewport {
       flex: 1 1 0%;
       min-height: 0;
       min-width: 0;
       overflow: auto;
     }
     .dw-right-pane {
       width: var(--right-w);
       min-width: 240px;
       max-width: 680px;
       flex-shrink: 0;
       height: 100%;
       background: var(--card);
       display: flex;
       flex-direction: column;
       overflow: hidden;
     }
     .dw-right-scroll {
       flex: 1;
       min-height: 0;
       overflow-y: auto;
       overflow-x: hidden;
     }
     .dw-resizer {
       width: 5px;
       flex-shrink: 0;
       background: var(--border);
       cursor: col-resize;
       position: relative;
       z-index: 15;
       user-select: none;
       transition: background-color 0.12s ease;
     }
     .dw-resizer::after {
       content: \"\";
       position: absolute;
       top: 50%;
       left: 1px;
       transform: translateY(-50%);
       width: 3px;
       height: 30px;
       border-left: 1px solid var(--text-faint);
       border-right: 1px solid var(--text-faint);
       opacity: 0.65;
     }
     .dw-resizer:hover,
     .dw-resizer.is-dragging {
       background: var(--dw-accent);
     }
     .dw-workbench-grid.left-collapsed .dw-left-pane,
     .dw-workbench-grid.left-collapsed #dwResizerLeft {
       display: none !important;
     }
     .dw-workbench-grid.right-collapsed .dw-right-pane,
     .dw-workbench-grid.right-collapsed #dwResizerRight {
       display: none !important;
     }
     @media (max-width: 1440px) {
       .dw-brand-ver { display: none !important; }
       .dw-step-btn { padding: 0 7px; font-size: 11.3px; }
       .dw-util-btn { padding: 0 6px; font-size: 10.4px; }
       .dw-lang-btn { padding: 0 6px; font-size: 10.2px; }
     }
     @media (max-width: 1280px) {
       #appCorpusStatusPill, .dw-brand .dw-vsep { display: none !important; }
     }
     @media (max-width: 900px) {
       .dw-workbench-grid {
         flex-direction: column;
         height: auto;
         overflow: visible;
       }
       .dw-left-pane,
       .dw-center-pane,
       .dw-right-pane {
         width: 100% !important;
         min-width: 0 !important;
         max-width: none !important;
         height: auto !important;
       }
       .dw-left-pane { border-bottom: 1px solid var(--border); }
       .dw-right-pane { border-top: 1px solid var(--border); }
       .dw-resizer { display: none !important; }
     }

     /* Rectangular Sub-Tabs inside Left Pane (+ Minimize Pin) */
     .dw-subtabs {
       display: grid;
       grid-template-columns: 1fr 1fr 1fr 32px;
       height: 36px;
       flex-shrink: 0;
       border-bottom: 1px solid var(--border);
       background: var(--surface-soft);
     }
     .dw-subtab-btn {
       height: 100%;
       border: none;
       border-right: 1px solid var(--border);
       border-bottom: 2px solid transparent;
       background: transparent;
       color: var(--text-muted);
       font-family: var(--font-sans);
       font-size: 0.88rem;
       font-weight: 500;
       cursor: pointer;
       white-space: nowrap;
       padding: 0 6px;
     }
     .dw-subtab-btn:last-child { border-right: none; }
     .dw-subtab-btn:hover { color: var(--text-primary); }
     .dw-subtab-btn.active {
       background: var(--card);
       color: var(--dw-accent);
       border-bottom-color: var(--dw-accent);
       font-weight: 600;
     }
     .dw-pane-min-btn {
       height: 100%;
       border: none;
       background: transparent;
       color: var(--text-muted);
       font-family: var(--font-mono);
       font-size: 0.9rem;
       font-weight: 600;
       cursor: pointer;
       display: flex;
       align-items: center;
       justify-content: center;
     }
     .dw-pane-min-btn:hover {
       background: var(--bg);
       color: var(--text-primary);
     }

     .dw-pane-section {
       padding: 11px 12px;
       border-bottom: 1px solid var(--border);
     }
     .dw-sec-head {
       display: flex;
       align-items: center;
       justify-content: space-between;
       gap: 6px;
       margin-bottom: 8px;
     }
     .dw-sec-title {
       font-size: 0.78rem;
       font-weight: 600;
       text-transform: uppercase;
       letter-spacing: 0.04em;
       color: var(--text-muted);
       margin: 0;
     }
     .dw-mono-tag {
       font-family: var(--font-mono);
       font-size: 0.78rem;
       color: var(--text-muted);
     }
     .dw-src-cfg-pill {
       font-family: var(--font-mono);
       font-size: 0.68rem;
       padding: 1px 4px;
       border: 1px solid var(--border);
       border-radius: 2px;
       color: var(--text-faint);
       background: var(--bg);
       margin-left: auto;
       line-height: 1.2;
       cursor: pointer;
     }
     .dw-src-cfg-pill.is-active {
       color: var(--dw-accent);
       border-color: var(--dw-accent);
       background: var(--dw-accent-soft);
     }
     .dw-subcfg-stack {
       display: flex;
       flex-direction: column;
       gap: 7px;
     }
     .dw-subcfg-card {
       border: 1px solid var(--border);
       border-left: 2px solid var(--dw-accent);
       border-radius: 2px;
       background: var(--surface-soft);
     }
     .dw-subcfg-head {
       padding: 5px 8px;
       display: flex;
       align-items: center;
       justify-content: space-between;
       gap: 6px;
       cursor: pointer;
       user-select: none;
     }
     .dw-subcfg-head:hover {
       background: var(--card);
     }
     .dw-subcfg-title {
       font-size: 0.82rem;
       font-weight: 600;
       color: var(--text-primary);
       display: inline-flex;
       align-items: center;
       gap: 5px;
     }
     .dw-subcfg-body {
       padding: 6px 8px 8px;
       border-top: 1px solid var(--border);
       background: var(--card);
     }
     .dw-subcfg-body .shiny-input-container {
       margin-bottom: 0;
     }
     .dw-subcfg-body .checkbox-inline {
       margin: 0 8px 3px 0;
       font-size: 0.79rem;
     }
     .dw-subcfg-card.is-collapsed .dw-subcfg-body {
       display: none;
     }

     /* Datawrapper 2-column horizontal property rows (Label left, 32px control right) */
     .prop-row {
       display: grid;
       grid-template-columns: 112px minmax(0, 1fr);
       align-items: center;
       gap: 8px;
       min-height: 32px;
       margin-bottom: 7px;
     }
     .prop-row:last-child { margin-bottom: 0; }
     .prop-label {
       font-size: 0.88rem;
       font-weight: 500;
       color: var(--text-body);
       margin: 0;
       line-height: 1.25;
     }
     .dw-check-row {
       display: flex;
       align-items: center;
       justify-content: space-between;
       min-height: 28px;
       font-size: 0.89rem;
       color: var(--text-body);
       margin-bottom: 4px;
     }
     .dw-check-row .form-group,
     .dw-check-row .checkbox {
       margin: 0 !important;
     }

     /* Global Sober Form Overrides (2px sharp corners, 32px height, zero blue glow) */
     .form-group { margin-bottom: 7px; }
     .prop-row .form-group,
     .omni-toolbar .form-group { margin-bottom: 0 !important; }
     .prop-row .shiny-input-container > div,
     .omni-toolbar .shiny-input-container > div,
     .shiny-input-container:has(> div > select.form-control) > div {
       position: relative;
       height: 2.28rem;
       overflow: hidden;
     }
     .prop-row .shiny-input-container > div::after,
     .prop-row .shiny-input-container::after,
     .omni-toolbar .shiny-input-container > div::after,
     .omni-toolbar .shiny-input-container::after,
     .selectize-input::after {
       display: none !important;
       content: none !important;
     }
     .form-control,
     .selectize-input,
     select.form-control,
     input[type=\"text\"].form-control,
     input[type=\"number\"].form-control,
     input[type=\"password\"].form-control {
       height: 2.28rem;
       min-height: 2.28rem;
       padding: 0.28rem 0.64rem;
       font-family: var(--font-sans);
       font-size: 0.9rem;
       line-height: 1.55;
       color: var(--text-primary);
       background-color: var(--bg);
       border: 1px solid var(--border);
       border-radius: 2px !important;
       box-shadow: none !important;
       outline: none;
       transition: border-color 0.12s ease;
     }
     select.form-control {
       appearance: none !important;
       -webkit-appearance: none !important;
       -moz-appearance: none !important;
       padding-right: 1.85rem !important;
       white-space: nowrap !important;
       overflow: hidden !important;
       text-overflow: ellipsis !important;
       display: block !important;
       width: 100% !important;
       background-image: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='11' height='11' viewBox='0 0 12 12' fill='none' stroke='%234b5563' stroke-width='1.7' stroke-linecap='round' stroke-linejoin='round'%3E%3Cpolyline points='2.5 4.5 6 8 9.5 4.5'/%3E%3C/svg%3E\") !important;
       background-repeat: no-repeat !important;
       background-position: right 8px center !important;
       background-size: 11px 11px !important;
     }
     textarea.form-control {
       height: auto;
       padding: 6px 8px;
       font-family: var(--font-mono);
       font-size: 0.84rem;
       border-radius: 2px !important;
     }
     .form-control:focus,
     .selectize-input.focus {
       border-color: var(--dw-accent) !important;
       box-shadow: none !important;
     }
     input[type=\"checkbox\"],
     input[type=\"radio\"] {
       accent-color: #1d81a2;
       cursor: pointer;
       width: 15px;
       height: 15px;
     }
     input[type=\"number\"]::-webkit-outer-spin-button,
     input[type=\"number\"]::-webkit-inner-spin-button {
       -webkit-appearance: none;
       margin: 0;
     }
     input[type=\"number\"] { -moz-appearance: textfield; }

     /* Crisp Rectangular Buttons (2px radius, 30px/34px uniform) */
     .btn-subtle,
     .dw-btn {
       box-sizing: border-box;
       height: 2.15rem;
       padding: 0 0.72rem;
       display: inline-flex;
       align-items: center;
       justify-content: center;
       gap: 5px;
       font-family: var(--font-sans);
       font-size: 0.86rem;
       font-weight: 500;
       color: var(--text-body);
       background: var(--bg);
       border: 1px solid var(--border);
       border-radius: 2px !important;
       text-decoration: none;
       cursor: pointer;
       white-space: nowrap;
     }
     .btn-subtle:hover:not(:disabled),
     .dw-btn:hover:not(:disabled) {
       background: var(--surface-soft);
       border-color: var(--border-strong);
       color: var(--text-primary);
       text-decoration: none;
     }
     .btn-subtle.is-active {
       border-color: var(--dw-accent);
       color: var(--dw-accent);
       background: var(--dw-accent-soft);
       font-weight: 600;
     }
     .btn-primary-clean,
     .dw-btn-primary {
       box-sizing: border-box;
       height: 2.42rem;
       padding: 0 0.93rem;
       display: inline-flex;
       align-items: center;
       justify-content: center;
       gap: 6px;
       font-family: var(--font-sans);
       font-size: 0.92rem;
       font-weight: 600;
       color: #ffffff !important;
       background: #1d81a2 !important;
       border: 1px solid #1d81a2 !important;
       border-radius: 2px !important;
       text-decoration: none;
       cursor: pointer;
       white-space: nowrap;
     }
     .btn-primary-clean:hover,
     .dw-btn-primary:hover {
       background: #15627c !important;
       border-color: #15627c !important;
     }
     .dw-btn-pending {
       border-left: 4px solid var(--warn-accent) !important;
     }

     /* =====================================================================
        Datawrapper Check & Describe Spreadsheet Table (Sticky 1px Cell Grid)
        ===================================================================== */
     #omniPreviewTable {
       display: block;
     }
     .dw-grid-table {
       width: 100%;
       border-collapse: collapse;
       text-align: left;
       font-size: 0.92rem;
     }
     .dw-grid-table th {
       position: sticky;
       top: 0;
       z-index: 4;
       background: var(--surface-soft);
       color: var(--text-muted);
       font-size: 0.82rem;
       font-weight: 600;
       padding: 8px 10px;
       border-right: 1px solid var(--border);
       box-shadow: inset 0 -1px 0 var(--border);
       white-space: nowrap;
       user-select: none;
     }
     .dw-grid-table.dw-corpus-table {
       table-layout: fixed;
       min-width: 620px;
       border-collapse: separate;
       border-spacing: 0;
     }
     .dw-grid-table.dw-corpus-table th {
       position: sticky;
       top: 0;
       z-index: 6;
       padding: 7px 6px;
       background: var(--surface-soft);
       border-bottom: 1px solid var(--border);
     }
     .dw-grid-table.dw-corpus-table td {
       padding: 7px 6px;
       background: var(--card);
     }
     .dw-grid-table.dw-corpus-table tbody tr:hover td {
       background: var(--surface-soft);
     }
     .dw-grid-table.dw-corpus-table tbody tr.is-selected td {
       background: var(--dw-accent-soft) !important;
     }
     .dw-grid-table th:last-child,
     .dw-grid-table td:last-child {
       border-right: none;
     }
     .dw-grid-table td {
       padding: 8px 10px;
       border-right: 1px solid var(--border);
       border-bottom: 1px solid var(--border);
       vertical-align: top;
       color: var(--text-body);
     }
     .dw-grid-table tbody tr {
       cursor: pointer;
     }
     .dw-grid-table tbody tr:hover {
       background: var(--surface-soft);
     }
     .dw-grid-table tbody tr.is-selected {
       background: var(--dw-accent-soft) !important;
     }
     .dw-st-inc { border-left: 3px solid var(--dw-accent) !important; }
     .dw-st-may { border-left: 3px solid var(--warn-accent) !important; }
     .dw-st-exc { border-left: 3px solid var(--danger-accent) !important; opacity: 0.62; }

     /* Segmented Filter Tabs */
     .dw-seg-group {
       display: inline-flex;
       height: 2.15rem;
       border: 1px solid var(--border);
       border-radius: 2px;
       overflow: hidden;
       background: var(--bg);
     }
     .dw-seg-btn {
       height: 100%;
       padding: 0 10px;
       border: none;
       border-right: 1px solid var(--border);
       background: transparent;
       color: var(--text-muted);
       font-family: var(--font-mono);
       font-size: 0.8rem;
       cursor: pointer;
       white-space: nowrap;
       font-variant-numeric: tabular-nums;
     }
     .dw-seg-btn:last-child { border-right: none; }
     .dw-seg-btn:hover { color: var(--text-primary); background: var(--surface-soft); }
     .dw-seg-btn.active {
       background: #1d81a2;
       color: #ffffff;
       font-weight: 600;
     }

     /* Flush Metrics Strip */
     .metrics-strip {
       display: grid;
       grid-template-columns: repeat(4, minmax(0, 1fr));
       border-bottom: 1px solid var(--border);
       background: var(--card);
       flex-shrink: 0;
     }
     .metric-cell {
       padding: 7px 12px;
       border-right: 1px solid var(--border);
       display: flex;
       align-items: baseline;
       justify-content: space-between;
       gap: 8px;
     }
     .metric-cell:last-child { border-right: none; }
     .metric-label {
       font-size: 0.8rem;
       color: var(--text-muted);
       font-weight: 500;
     }
     .metric-number {
       font-family: var(--font-mono);
       font-size: 0.94rem;
       font-weight: 600;
       color: var(--text-primary);
       font-variant-numeric: tabular-nums;
     }

     /* Secondary Panels (Steps 3, 4, About, Credentials) */
     .dw-stage-wrap {
       max-width: 1180px;
       margin: 0 auto;
       padding: 18px 20px 48px;
     }
     .soft-block,
     .dw-box {
       background: var(--card);
       border: 1px solid var(--border);
       border-radius: 2px;
       padding: 14px 16px;
       margin-bottom: 14px;
     }
     .page-title {
       font-size: 1.15rem;
       font-weight: 600;
       color: var(--text-primary);
       margin: 0 0 4px 0;
     }
     .eyebrow-date {
       display: block;
       font-family: var(--font-mono);
       font-size: 0.78rem;
       color: var(--text-muted);
       margin-bottom: 2px;
     }
     .editorial-lead {
       font-size: 0.92rem;
       color: var(--text-muted);
       margin: 0 0 12px 0;
     }
     .section-heading {
       font-size: 0.78rem;
       font-weight: 600;
       text-transform: uppercase;
       letter-spacing: 0.045em;
       color: var(--text-muted);
       margin: 16px 0 8px;
     }
     .repo-index-grid {
       display: grid;
       grid-template-columns: repeat(2, minmax(0, 1fr));
       gap: 0 24px;
     }
     @media (max-width: 860px) { .repo-index-grid { grid-template-columns: 1fr; } }
     .feed-list { list-style: none; padding: 0; margin: 0; }
     .feed-item { border-bottom: 1px solid var(--border); padding: 10px 0; }
     .feed-item:first-child { border-top: 1px solid var(--border); }
     .feed-title { font-size: 0.92rem; font-weight: 600; color: var(--text-primary); }
     .feed-summary { margin: 3px 0 0; font-size: 0.88rem; color: var(--text-muted); }

     /* Keyword highlights & Bibliographic Record Sheet in Right Inspector */
     mark.hl, .hl-inc {
       background: var(--hl-bg);
       color: var(--text-primary);
       border-bottom: 1.5px solid var(--hl-underline);
       font-weight: 500;
       padding: 0 2px;
       border-radius: 2px;
     }
     .hl-exc {
       background: rgba(245, 158, 11, 0.16);
       color: var(--text-primary);
       border-bottom: 1.5px solid var(--warn-accent);
       padding: 0 2px;
       border-radius: 2px;
     }
     .dw-insp-sheet {
       display: flex;
       flex-direction: column;
       gap: 0.75rem;
     }
     .dw-insp-title {
       font-size: 1.05rem;
       font-weight: 600;
       color: var(--text-primary);
       line-height: 1.4;
       letter-spacing: -0.005em;
     }
     .dw-insp-meta {
       display: grid;
       grid-template-columns: 4.8rem minmax(0, 1fr);
       gap: 0.28rem 0.5rem;
       font-size: 0.86rem;
       line-height: 1.45;
       padding: 0.55rem 0.65rem;
       background: var(--surface-soft);
       border: 1px solid var(--border);
       border-radius: 2px;
     }
     .dw-insp-meta-lbl {
       color: var(--text-muted);
       font-weight: 500;
     }
     .dw-insp-meta-val {
       color: var(--text-primary);
       word-break: break-word;
     }
     .dw-insp-abstract {
       font-size: 0.95rem;
       line-height: 1.68;
       color: var(--text-body);
       padding: 0.7rem 0.8rem;
       background: var(--surface-soft);
       border: 1px solid var(--border);
       border-left: 3px solid var(--dw-accent);
       border-radius: 2px;
       white-space: pre-line;
     }
     .dw-kw-wrap {
       display: flex;
       flex-wrap: wrap;
       gap: 4px;
     }
     .dw-kw-chip {
       font-family: var(--font-mono);
       font-size: 0.75rem;
       line-height: 1.35;
       padding: 2px 6px;
       border: 1px solid var(--border);
       border-radius: 2px;
       background: var(--surface-soft);
       color: var(--text-body);
     }
     .dw-status-badge {
       font-family: var(--font-mono);
       font-size: 0.73rem;
       font-weight: 600;
       padding: 1px 6px;
       border-radius: 2px;
       border: 1px solid var(--border);
     }
     .dw-status-inc { color: var(--dw-accent); border-color: var(--dw-accent); background: var(--dw-accent-soft); }
     .dw-status-may { color: var(--warn-accent); border-color: var(--warn-accent); background: rgba(245, 158, 11, 0.12); }
     .dw-status-exc { color: var(--danger-accent); border-color: var(--danger-accent); background: rgba(239, 68, 68, 0.12); }
     #omniSideIncludeBtn.is-active { border-color: var(--dw-accent); color: var(--dw-accent); background: var(--dw-accent-soft); font-weight: 600; }
     #omniSideMaybeBtn.is-active { border-color: var(--warn-accent); color: var(--warn-accent); background: rgba(245, 158, 11, 0.14); font-weight: 600; }
     #omniSideExcludeBtn.is-active { border-color: var(--danger-accent); color: var(--danger-accent); background: rgba(239, 68, 68, 0.14); font-weight: 600; }
     .sr-only-shiny {
       position: absolute !important;
       width: 1px !important;
       height: 1px !important;
       padding: 0 !important;
       margin: -1px !important;
       overflow: hidden !important;
       clip: rect(0, 0, 0, 0) !important;
       white-space: nowrap !important;
       border: 0 !important;
     }
     [data-theme=\"dark\"] .form-control,
     [data-theme=\"dark\"] .selectize-input,
     [data-theme=\"dark\"] .modal-content {
       background-color: var(--bg) !important;
       color: var(--text-primary) !important;
       border-color: var(--border) !important;
     }
     [data-theme=\"dark\"] select.form-control {
       background-image: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='11' height='11' viewBox='0 0 12 12' fill='none' stroke='%23a1a9b3' stroke-width='1.7' stroke-linecap='round' stroke-linejoin='round'%3E%3Cpolyline points='2.5 4.5 6 8 9.5 4.5'/%3E%3C/svg%3E\") !important;
     }
     [data-theme=\"dark\"] .modal-header,
     [data-theme=\"dark\"] .modal-footer {
       background-color: var(--surface-soft) !important;
       border-color: var(--border) !important;
       color: var(--text-primary) !important;
     }
     [data-theme=\"dark\"] .close {
       color: var(--text-primary) !important;
       opacity: 0.85;
       text-shadow: none;
     }
     /* Crisp Light/Dark Shiny Progress & Notification Styling */
     #shiny-notification-panel {
       width: 370px;
       max-width: calc(100vw - 24px);
     }
     .shiny-notification {
       background-color: var(--card) !important;
       color: var(--text-primary) !important;
       border: 1px solid var(--border-strong) !important;
       border-left: 3px solid var(--dw-accent) !important;
       border-radius: 2px !important;
       opacity: 1 !important;
       box-shadow: 0 6px 20px rgba(0, 0, 0, 0.22) !important;
     }
     .shiny-progress-notification .progress {
       height: 6px !important;
       margin-bottom: 8px !important;
       background-color: var(--surface-soft) !important;
       border-radius: 2px !important;
       box-shadow: none !important;
     }
     .shiny-progress-notification .progress-bar {
       background-color: var(--dw-accent) !important;
       transition: width 0.18s ease !important;
     }
     .shiny-progress-notification .progress-message {
       font-weight: 600 !important;
       font-size: 0.88rem !important;
       color: var(--text-primary) !important;
       display: block;
     }
     .shiny-progress-notification .progress-detail {
       font-family: var(--font-mono) !important;
       font-size: 0.78rem !important;
       color: var(--text-muted) !important;
       display: block;
       margin-top: 3px;
       word-break: break-word;
     }
     .shiny-notification-close {
       color: var(--text-muted) !important;
     }"
  ))
}

#' Run the standalone bibliolatam Shiny application
#'
#' Launches the interactive bibliolatam scientometric workbench featuring a
#' Datawrapper-inspired 4-step analytical pipeline (1. Strategy & Collection,
#' 2. Cleaning & PRISMA Screening, 3. Duplicate Audit & VOSviewer Thesaurus,
#' 4. Analytical Readiness & Export), a flush 3-pane master-detail data grid,
#' unified API + local file ingestion, and trilingual support (`en`, `pt`, `es`).
#'
#' @param port Integer. The TCP port that the application should listen on. Default is NULL.
#' @param host Character. The IPv4 address that the application should listen on. Default is "127.0.0.1".
#' @param launch.browser Logical. If TRUE, the system's default web browser will be launched. Default is interactive().
#' @param default_lang Character. Default interface language: "en" (English), "pt" (Portuguese), or "es" (Spanish). Default is "en".
#' @return A Shiny app object representing the interactive bibliolatam application, which runs locally when executed interactively.
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(port = getOption("shiny.port"),
                    host = getOption("shiny.host", "127.0.0.1"),
                    launch.browser = interactive(),
                    default_lang = c("en", "pt", "es")) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required to run the application. Please install with install.packages('shiny').", call. = FALSE)
  }

  default_lang <- match.arg(default_lang)

  ui <- shiny::fluidPage(
    title = "bibliolatam \u2014 Scientometric Workbench",
    theme = NULL,
    shiny::tags$head(
      shiny::tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      shiny::tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
      shiny::tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@400;500;600&display=swap"),
      bran_design_css(),
      bl_i18n_script(default_lang = default_lang),
      shiny::tags$script(shiny::HTML(
        "$(document).ready(function() {
           // Restore theme
           try {
             var savedTheme = localStorage.getItem('bibliolatam_theme') || 'light';
             if (savedTheme === 'dark') document.documentElement.setAttribute('data-theme', 'dark');
           } catch(e) {}

           // Font scale / Zoom stepper for laptop readability (80% - 140% in 10% steps)
           function applyDwZoom(z) {
             var num = parseFloat(z);
             if (isNaN(num)) num = 1;
             num = Math.max(0.80, Math.min(1.40, Math.round(num * 100) / 100));
             window._dwZoom = num;
             document.documentElement.style.setProperty('--dw-zoom', String(num));
             document.documentElement.style.setProperty('font-size', (14 * num).toFixed(2) + 'px', 'important');
             $('.dw-zoom-btn').removeClass('active');
             if (num < 0.99) $('#dwFontDec').addClass('active');
             else if (num > 1.01) $('#dwFontInc').addClass('active');
             else $('#dwFontReset').addClass('active');
             $('#dwFontReset').text(Math.abs(num - 1) < 0.01 ? 'A' : (Math.round(num * 100) + '%'));
             $('#dwFontDec').css('opacity', num <= 0.801 ? '0.45' : '1');
             $('#dwFontInc').css('opacity', num >= 1.399 ? '0.45' : '1');
             try { localStorage.setItem('bibliolatam_zoom', String(num)); } catch(e) {}
           }
           try {
             var savedZoom = localStorage.getItem('bibliolatam_zoom') || '1';
             applyDwZoom(savedZoom);
           } catch(e) { applyDwZoom(1); }

           $(document).off('click.dwZoom', '.dw-zoom-btn').on('click.dwZoom', '.dw-zoom-btn', function() {
             var id = $(this).attr('id');
             var cur = typeof window._dwZoom === 'number' ? window._dwZoom : 1;
             if (id === 'dwFontDec') applyDwZoom(cur - 0.10);
             else if (id === 'dwFontInc') applyDwZoom(cur + 0.10);
             else applyDwZoom(1);
           });

           $(document).off('click.dwTheme', '#theme-toggle').on('click.dwTheme', '#theme-toggle', function() {
             var isDark = document.documentElement.getAttribute('data-theme') === 'dark';
             if (isDark) {
               document.documentElement.removeAttribute('data-theme');
               try { localStorage.setItem('bibliolatam_theme', 'light'); } catch(e) {}
             } else {
               document.documentElement.setAttribute('data-theme', 'dark');
               try { localStorage.setItem('bibliolatam_theme', 'dark'); } catch(e) {}
             }
           });

           // Linear 4-Step Pipeline + Utility Panels (Import / APIs / About)
           window.setBibliolatamStep = function(stepKey) {
             $('.dw-topbar .dw-step-btn, .dw-topbar .dw-util-btn[data-step]').removeClass('active');
             $('.dw-topbar [data-step=\"' + stepKey + '\"]').addClass('active');

             if (stepKey === '1' || stepKey === '2' || stepKey === '3' || stepKey === '4') {
               $('.dw-topbar [data-step=\"1\"]').addClass('active');
               $('.dw-main-canvas > .tab-panel').removeClass('active');
               $('#search-tab').addClass('active');
               if (typeof window.activateOmniInternalStep === 'function') {
                 window.activateOmniInternalStep(stepKey);
               }
             } else if (stepKey === 'import') {
               $('.dw-main-canvas > .tab-panel').removeClass('active');
               $('#import-tab').addClass('active');
             } else if (stepKey === 'settings') {
               $('.dw-main-canvas > .tab-panel').removeClass('active');
               $('#settings-tab').addClass('active');
             } else if (stepKey === 'about') {
               $('.dw-main-canvas > .tab-panel').removeClass('active');
               $('#about-tab').addClass('active');
             }
           };

           $(document).off('click.dwStepper', '[data-step]').on('click.dwStepper', '[data-step]', function() {
             var sk = $(this).attr('data-step');
             if (sk) window.setBibliolatamStep(sk);
           });
         });"
      ))
    ),
    shiny::div(
      class = "dw-shell",
      # 40px Datawrapper Scientific Instrument Topbar
      shiny::tags$header(
        class = "dw-topbar",
        shiny::div(
          class = "dw-brand",
          shiny::span(class = "dw-brand-name", "bibliolatam"),
          shiny::span(class = "dw-brand-ver", "1.1.0"),
          shiny::span(class = "dw-vsep"),
          shiny::uiOutput("appCorpusStatusPill", inline = TRUE)
        ),

        shiny::tags$nav(
          class = "dw-stepper",
          `aria-label` = "Workspace navigation",
          shiny::tags$button(
            type = "button",
            class = "dw-step-btn active",
            `data-step` = "1",
            shiny::span("Omnisearch")
          )
        ),

        shiny::div(
          class = "dw-topbar-right",
          shiny::tags$button(
            type = "button",
            class = "dw-util-btn",
            `data-step` = "import",
            shiny::span(bl_i18n("dw_util_import", default_lang), `data-i18n` = "dw_util_import")
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-util-btn",
            `data-step` = "settings",
            id = "dwTopApisBtn",
            shiny::span(bl_i18n("dw_util_apis", default_lang), `data-i18n` = "dw_util_apis")
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-util-btn",
            `data-step` = "about",
            shiny::span(bl_i18n("tab_about", default_lang), `data-i18n` = "tab_about")
          ),
          shiny::div(
            class = "dw-lang-seg",
            role = "group",
            title = "Tamanho do texto / Escala",
            shiny::tags$button(type = "button", id = "dwFontDec", class = "dw-lang-btn dw-zoom-btn", `data-zoom` = "0.92", "A-"),
            shiny::tags$button(type = "button", id = "dwFontReset", class = "dw-lang-btn dw-zoom-btn active", `data-zoom` = "1", "A"),
            shiny::tags$button(type = "button", id = "dwFontInc", class = "dw-lang-btn dw-zoom-btn", `data-zoom` = "1.10", "A+")
          ),
          shiny::tags$button(
            type = "button",
            id = "theme-toggle",
            class = "dw-util-btn",
            title = "Alternar tema claro/escuro",
            shiny::HTML('<svg class="icon-sun" width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8"><circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 12h2M20 12h2M4.93 19.07l1.41-1.41M17.66 6.34l1.41-1.41"/></svg><svg class="icon-moon" width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8"><path d="M20.5 14.5A8.5 8.5 0 0 1 9.5 3.5a8.5 8.5 0 1 0 11 11z"/></svg>')
          ),
          shiny::div(
            class = "dw-lang-seg",
            role = "group",
            shiny::tags$button(type = "button", class = if (default_lang == "pt") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_pt", onclick = "setBibliolatamLang('pt')", "PT"),
            shiny::tags$button(type = "button", class = if (default_lang == "es") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_es", onclick = "setBibliolatamLang('es')", "ES"),
            shiny::tags$button(type = "button", class = if (default_lang == "en") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_en", onclick = "setBibliolatamLang('en')", "EN")
          )
        )
      ),

      shiny::tags$main(
        class = "dw-main-canvas",
        id = "main-canvas",
        shiny::tags$section(id = "search-tab", class = "tab-panel active", omnisearchUI(lang = default_lang)),
        shiny::tags$section(id = "import-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", importHubUI(lang = default_lang))),
        shiny::tags$section(id = "settings-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", settingsUI(lang = default_lang))),
        shiny::tags$section(id = "about-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", bibliolatamInfoUI(lang = default_lang)))
      )
    )
  )

  server <- function(input, output, session) {
    values <- shiny::reactiveValues(M = NULL, Morig = NULL, external_push = NULL)
    settings <- settingsServer(input, output, session, values = values)
    omnisearchServer(input, output, session, values = values, settings = settings)
    importHubServer(input, output, session, values = values, settings = settings)

    output$appCorpusStatusPill <- shiny::renderUI({
      lang <- if (!is.null(input$current_lang) && nzchar(input$current_lang)) tolower(input$current_lang) else default_lang
      n_rec <- if (is.data.frame(values$M)) nrow(values$M) else 0L
      shiny::tags$span(
        if (n_rec > 0L) sprintf(bl_i18n("header_corpus_pill", lang), n_rec) else bl_i18n("header_corpus_empty", lang),
        style = sprintf(
          "font-family:var(--font-mono);font-size:11px;color:%s;",
          if (n_rec > 0L) "var(--dw-accent)" else "var(--text-muted)"
        )
      )
    })
  }

  shiny::shinyApp(
    ui = ui,
    server = server,
    options = list(port = port, host = host, launch.browser = launch.browser)
  )
}
