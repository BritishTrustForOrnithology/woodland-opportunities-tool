# R/02_theme.R
# Loaded automatically by Shiny (files in R/ run in alphabetical order
# before app.R). Bootstrap theme, CSS and client-side scripts.

# ----------------------------
# 5. Theme and CSS
# ----------------------------

app_theme <- bs_theme(
  version = 5,
  bg = "#FDFDFD",
  fg = "#191919",
  primary = "#3F7021",
  secondary = "#F5F5F5",
  success = "#216c72",
  base_font = font_collection("Arial", "Helvetica", "sans-serif"),
  heading_font = font_collection("Arial", "Helvetica", "sans-serif")
)

app_css <- tags$head(
  tags$style(HTML("
      /* Loading spinner shown until a map has been created. */
      .leaflet.html-widget-output:not(.leaflet-container) {
        position: relative;
      }
      .leaflet.html-widget-output:not(.leaflet-container)::before {
        content: '';
        position: absolute;
        left: 50%;
        top: 45%;
        width: 44px;
        height: 44px;
        margin: -22px 0 0 -22px;
        border: 5px solid #d9e2d3;
        border-top-color: #3F7021;
        border-radius: 50%;
        animation: map-spin 0.9s linear infinite;
      }
      .leaflet.html-widget-output:not(.leaflet-container)::after {
        content: 'Loading map\\2026';
        position: absolute;
        left: 0;
        right: 0;
        top: calc(45% + 34px);
        text-align: center;
        color: #4a4a4a;
      }
      @keyframes map-spin {
        to { transform: rotate(360deg); }
      }

      :root {
        --bto-green: #3F7021;
        --bto-light-green: #ABC44B;
        --bto-yellow: #F0DC7D;
        --page-background: #FDFDFD;
        --sidebar-background: #F5F5F5;
        --text-colour: #191919;
        --border-colour: #B1B1B1;
      }

      html, body {
        margin: 0;
        background: var(--page-background) !important;
        color: var(--text-colour) !important;
        font-family: Arial, Helvetica, sans-serif !important;
        font-size: 16px;
      }

      body {
        overflow-y: auto !important;
      }

      .container-fluid { padding: 0; }

      .top-strip {
        height: 10px;
        background: var(--bto-light-green);
      }

      .site-header {
        min-height: 73px;
        padding: 7px 18px;
        display: flex;
        align-items: center;
        background: #001522;
        color: #ffffff;
      }

      .bto-app-brand {
        display: inline-flex;
        align-items: center;
        gap: 10px;
        white-space: nowrap;
        cursor: pointer;
        color: #ffffff;
        letter-spacing: 0.2px;
      }

      .bto-brand-copy {
        display: flex;
        flex-direction: column;
        line-height: 1.08;
      }

      .bto-brand-title {
        font-size: 34px;
        font-weight: 400;
      }

      .bto-brand-subtitle {
        margin-top: 5px;
        color: #E8E8E8;
        font-size: 15px;
        font-weight: 400;
        letter-spacing: 0;
      }

      .bto-app-brand img {
        width: auto;
        height: 48px;
        object-fit: contain;
        background: transparent;
        border-radius: 0;
        padding: 0;
      }

      .page-content {
        padding: 28px 16px 20px;
      }

      .woodland-tabs .nav-tabs {
        width: 100%;
        margin: 0;
        padding: 0;
        background: transparent;
        border-bottom: 1px solid var(--border-colour);
        flex-wrap: nowrap;
        overflow-x: auto;
        overflow-y: hidden;
        -webkit-overflow-scrolling: touch;
        scrollbar-width: thin;
        scrollbar-color: var(--border-colour) transparent;
      }

      .woodland-tabs .nav-tabs::-webkit-scrollbar {
        height: 6px;
      }

      .woodland-tabs .nav-tabs::-webkit-scrollbar-thumb {
        background: var(--border-colour);
        border-radius: 3px;
      }

      .woodland-tabs .nav-tabs .nav-item {
        flex: 0 0 auto;
      }

      .woodland-tabs .nav-tabs .nav-link {
        margin: 0 2px -1px 0;
        padding: 8px 16px;
        color: var(--bto-green) !important;
        border: 1px solid transparent;
        border-radius: 5px 5px 0 0;
        white-space: nowrap;
      }

      .woodland-tabs .nav-tabs .nav-link.active,
      .woodland-tabs .nav-tabs .nav-link.show {
        color: #000000 !important;
        background: var(--page-background) !important;
        font-weight: 400;
        border-color: var(--border-colour) var(--border-colour) var(--page-background);
        border-radius: 5px 5px 0 0;
        box-shadow: none;
      }

      /* Sub-tabs (View scenarios, Select an area, Case studies): white boxes
         with a curved green outline, set lower than the top-level tabs. */
      .woodland-tabs .nav-pills {
        gap: 10px;
        flex-wrap: wrap;
        margin: 22px 0 16px;
      }

      .woodland-tabs .nav-pills .nav-link {
        background: #ffffff !important;
        color: var(--bto-green) !important;
        border: 2px solid var(--bto-green);
        border-radius: 12px;
        padding: 4px 14px;
        font-size: 0.85rem;
        font-weight: 600;
      }

      .woodland-tabs .nav-pills .nav-link:hover,
      .woodland-tabs .nav-pills .nav-link:focus {
        background: #eef4e8 !important;
      }

      .woodland-tabs .nav-pills .nav-link.active,
      .woodland-tabs .nav-pills .show > .nav-link {
        background: var(--bto-green) !important;
        color: #ffffff !important;
      }

      .woodland-tabs .nav-tabs .nav-link:not(.active):hover,
      .woodland-tabs .nav-tabs .nav-link:not(.active):focus {
        color: #2F5518 !important;
        background: #F5F5F5 !important;
      }

      .tab-intro {
        max-width: 980px;
        margin: 22px 0 20px;
        font-size: 16px;
        line-height: 1.5;
      }

      .tab-intro p {
        margin: 0 0 6px;
      }

      .prediction-caveat {
        max-width: 1180px;
        margin: 0 0 18px;
        padding: 14px 16px;
        color: #4A241C;
        background: #FFF4EF;
        border: 1px solid #E7B6A8;
        border-left: 5px solid #C54E32;
        border-radius: 6px;
        line-height: 1.5;
      }

      .prediction-caveat-title {
        margin-bottom: 4px;
        font-weight: 700;
      }

      .prediction-caveat p {
        margin: 0 0 14px;
      }

      .prediction-caveat p:last-child {
        margin-bottom: 0;
      }

      /* Full width, so the bars line up with the sidebar and map below. */
      .map-guidance-accordion {
        width: 100%;
        margin: 18px 0;
      }

      .map-guidance-accordion .accordion-body .tab-intro {
        max-width: none;
        margin: 0;
      }

      .map-guidance-accordion .prediction-caveat {
        max-width: none;
        margin-bottom: 0;
      }

      .map-guidance-accordion .accordion-button {
        font-weight: 700;
      }

      .about-accordion .accordion-button {
        font-weight: 700;
      }

      .map-guidance-accordion .accordion-body p:last-child {
        margin-bottom: 0;
      }

      .btn.btn-primary,
      .action-button.btn-primary {
        background: var(--bto-green) !important;
        background-image: none !important;
        border-color: var(--bto-green) !important;
        border-radius: 7px !important;
        color: #ffffff !important;
        font-weight: 400;
      }

      .btn.btn-primary:hover,
      .btn.btn-primary:focus,
      .action-button.btn-primary:hover,
      .action-button.btn-primary:focus {
        background-color: #315A19 !important;
        background-image: none !important;
        border-color: #315A19 !important;
        color: #ffffff !important;
      }

      .btn-secondary,
      .btn-default:not(.btn-primary) {
        background: #ffffff !important;
        border-color: var(--border-colour) !important;
        color: var(--text-colour) !important;
      }

      .results-table-button {
        display: flex !important;
        align-items: center;
        justify-content: space-between;
        min-height: 38px;
        margin-top: 8px;
        margin-bottom: 18px;
        padding-left: 12px;
        padding-right: 12px;
        text-decoration: none !important;
      }

      .results-table-button:hover,
      .results-table-button:focus {
        background: #EEF3EA !important;
        border-color: var(--bto-green) !important;
        color: var(--text-colour) !important;
      }

      .results-table-button-arrow {
        color: var(--bto-green);
        font-size: 20px;
        line-height: 1;
      }

      .btn-download,
      .shiny-download-link {
        background: var(--bto-yellow) !important;
        border: 1px solid var(--bto-yellow) !important;
        border-radius: 5px !important;
        color: #000000 !important;
        text-decoration: none !important;
      }

      .form-select,
      .form-control,
      .selectize-input,
      .selectize-control.single .selectize-input {
        min-height: 37px;
        border-radius: 5px !important;
        border: 1px solid var(--border-colour) !important;
        background: var(--page-background) !important;
        color: var(--text-colour) !important;
        box-shadow: none !important;
      }

      .selectize-dropdown,
      .selectize-dropdown-content,
      .selectize-dropdown .option {
        background: #ffffff !important;
        color: var(--text-colour) !important;
      }

      .irs--shiny .irs-bar,
      .irs--shiny .irs-single,
      .irs--shiny .irs-from,
      .irs--shiny .irs-to {
        background: var(--bto-green) !important;
        border-color: var(--bto-green) !important;
      }

      .card {
        border-radius: 6px !important;
        border: 1px solid var(--border-colour) !important;
        overflow: hidden;
        background: var(--page-background) !important;
        box-shadow: none !important;
      }

      .partner-logos {
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 12px 24px;
        margin-bottom: 12px;
      }
      .partner-logo {
        display: inline-flex;
        align-items: center;
        gap: 8px;
        color: inherit;
        text-decoration: none;
      }
      .partner-label {
        font-size: 13px;
        font-weight: 600;
        max-width: 110px;
        line-height: 1.2;
      }
      .partner-logo img {
        height: 52px;
        max-width: 170px;
        object-fit: contain;
      }
      .scenario-builder-card .card-body {
        overflow-y: auto;
        background: var(--sidebar-background) !important;
      }

      .comparison-controls-card,
      .comparison-controls-card > .card-body,
      .comparison-controls-card .bslib-grid {
        overflow: visible !important;
      }

      .comparison-controls-card {
        position: relative !important;
        z-index: 10000 !important;
      }

      .comparison-controls-card .selectize-control {
        position: relative;
        z-index: 10001 !important;
      }

      .comparison-controls-card .selectize-control.dropdown-active {
        z-index: 20000 !important;
      }

      .comparison-controls-card .selectize-dropdown {
        z-index: 20001 !important;
      }

      /* Keep both Leaflet panes below the open comparison menus. */
      .comparison-controls-card + .bslib-grid {
        position: relative;
        z-index: 1;
      }

      .aoi-draw-help {
        margin: 6px 0 18px;
        color: var(--bs-secondary-color);
        font-size: 14px;
      }

      /* Zipped-shapefile upload styling is currently disabled.
      .aoi-upload-control .btn-file {
        color: #ffffff !important;
        background: var(--bto-green) !important;
        border-color: var(--bto-green) !important;
      }

      .aoi-upload-control .btn-file:hover,
      .aoi-upload-control .btn-file:focus {
        background: #2F5518 !important;
        border-color: #2F5518 !important;
      }
      */

      .scenario-layout {
        gap: 0 !important;
        overflow: hidden;
        border: 1px solid var(--border-colour);
        border-radius: 0 !important;
      }

      .scenario-layout > .card {
        margin: 0 !important;
        border: 0 !important;
        border-radius: 0 !important;
        box-shadow: none !important;
      }

      .scenario-layout .card,
      .scenario-layout .card-header,
      .scenario-layout .card-body,
      .scenario-layout .card-footer,
      .scenario-layout .leaflet,
      .scenario-layout .leaflet-container,
      .scenario-layout .html-widget {
        border-radius: 0 !important;
      }

      .scenario-layout > .scenario-builder-card {
        border-right: 1px solid var(--border-colour) !important;
      }

      .scenario-builder-card .form-group,
      .scenario-builder-card .shiny-input-container,
      .scenario-builder-card .btn.w-100,
      .scenario-builder-card .shiny-download-link.w-100 {
        width: 100% !important;
        max-width: 100% !important;
      }

      .scenario-builder-card label,
      .scenario-builder-card .form-label {
        font-weight: 400;
        color: var(--text-colour);
      }

      .card-header {
        padding: 13px 16px;
        font-size: 20px;
        font-weight: 400;
        color: var(--text-colour) !important;
        background: var(--sidebar-background) !important;
        border-bottom: 1px solid var(--border-colour) !important;
      }

      .strategic-summary-card {
        margin-top: 16px;
      }

      .woodland-tabs > .tabbable > .tab-content,
      .woodland-tabs .tab-content {
        padding: 0 !important;
      }

      a { color: var(--bto-green); }
      a:hover, a:focus { color: #2F5518; }

      table { width: 100%; }
      table th {
        background: var(--sidebar-background) !important;
        font-weight: 600;
      }
      table th, table td {
        padding: 10px 12px !important;
        border-bottom: 1px solid #D8D8D8 !important;
      }

      .leaflet-container {
        background: #eef1eb;
      }

      .results-jump-bar {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 16px;
        margin: 12px 0 16px 0;
        padding: 13px 16px;
        border: 1px solid var(--border-colour);
        border-left: 5px solid var(--bto-green);
        background: #f3f6f0;
        color: var(--text-colour) !important;
        text-decoration: none !important;
        cursor: pointer;
      }

      .results-jump-bar:hover,
      .results-jump-bar:focus {
        background: #e8efe3;
        color: var(--text-colour) !important;
      }

      .results-jump-copy strong,
      .results-jump-copy span {
        display: block;
      }

      .results-jump-copy span {
        margin-top: 2px;
        font-size: 0.92rem;
      }

      .results-jump-arrow {
        flex: 0 0 auto;
        color: var(--bto-green);
        font-size: 24px;
        line-height: 1;
      }

      @media (max-width: 850px) {
        .bto-brand-title { font-size: 27px; }
        .bto-brand-subtitle {
          max-width: 420px;
          white-space: normal;
          font-size: 13px;
        }
        .page-content { padding: 20px 10px; }
        .woodland-tabs .nav-tabs .nav-link { padding: 8px 10px; }
        .scenario-layout > .scenario-builder-card {
          border-right: 0 !important;
          border-bottom: 1px solid var(--border-colour) !important;
        }
        .card { margin-bottom: 14px; }
      }
    "))
)

# Client-side interaction helpers.
nav_order_script <- tags$script(HTML("
  Shiny.addCustomMessageHandler(
    'set_prediction_button_disabled',
    function(message) {
      const button = document.getElementById(message.id);
      if (!button) return;
      button.disabled = Boolean(message.disabled);
      button.setAttribute(
        'aria-busy',
        message.disabled ? 'true' : 'false'
      );
    }
  );

  Shiny.addCustomMessageHandler('focus_aoi_name', function(message) {
    function focusNameInput(attempt) {
      const input = document.getElementById('aoi_name');
      if (!input) {
        if (attempt < 10) {
          window.setTimeout(function() {
            focusNameInput(attempt + 1);
          }, 100);
        }
        return;
      }

      input.scrollIntoView({behavior: 'smooth', block: 'center'});
      window.setTimeout(function() {
        input.focus();
        input.select();
      }, 150);
    }

    focusNameInput(0);
  });

  // Selectize marks its inputs autocomplete='new-password', which makes
  // password managers offer to fill them (rstudio/shiny issue 4086).
  function stopPasswordManagers() {
    document.querySelectorAll(
      '.selectize-input input:not([data-lpignore]), #aoi_name:not([data-lpignore])'
    ).forEach(function(input) {
      input.setAttribute('autocomplete', 'off');
      input.setAttribute('data-lpignore', 'true');
      input.setAttribute('data-1p-ignore', '');
      input.setAttribute('data-bwignore', 'true');
      input.setAttribute('data-form-type', 'other');
    });
  }
  new MutationObserver(stopPasswordManagers).observe(
    document.documentElement, {childList: true, subtree: true}
  );

  Shiny.addCustomMessageHandler(
    'scroll_to_results',
    function(message) {
      const target = document.getElementById(message.id);
      if (target) {
        const resultsButton = target.querySelector(
          '.accordion-button.collapsed'
        );
        if (resultsButton) resultsButton.click();

        window.setTimeout(function() {
          target.scrollIntoView({behavior: 'smooth', block: 'start'});
        }, 150);
      }
    }
  );

  function leafletMapFromWidget(outputId) {
    if (typeof HTMLWidgets === 'undefined') return null;
    const widget = HTMLWidgets.find('#' + outputId);
    if (!widget || typeof widget.getMap !== 'function') return null;
    return widget.getMap();
  }

  function refreshLeafletWhenVisible(outputId, readyInput, attempt) {
    const container = document.getElementById(outputId);
    const map = leafletMapFromWidget(outputId);
    const visible = container &&
      container.getBoundingClientRect().width > 10 &&
      container.getBoundingClientRect().height > 10;

    if (!map || !visible) {
      if (attempt < 30) {
        window.setTimeout(function() {
          refreshLeafletWhenVisible(outputId, readyInput, attempt + 1);
        }, 100);
      }
      return;
    }

    map.invalidateSize({animate: false, pan: false});
    window.setTimeout(function() {
      map.invalidateSize({animate: false, pan: false});
    }, 250);

    if (readyInput) {
      Shiny.setInputValue(readyInput, Date.now(), {priority: 'event'});
    }
  }

  Shiny.addCustomMessageHandler('refresh_leaflet', function(message) {
    refreshLeafletWhenVisible(message.id, message.readyInput, 0);
  });

  $(document).on('shown.bs.tab', function(event) {
    const tabValue = event.target &&
      event.target.getAttribute('data-value');
    if (tabValue === 'Strategic nature areas') {
      refreshLeafletWhenVisible('lnrs_map', 'lnrs_map_ready', 0);
    }
  });

"))
