/* ==========================================================================
   bibliolatam Omnisearch Workbench Controller
   Handles Simple/Advanced mode, dynamic Boolean builder, animated panes &
   accordions, source pills, keyboard PRISMA screening, skeleton shimmer,
   single floating progress card, popover menu, and tooltips.
   ========================================================================== */

$(document).ready(function() {
  $('#omniYearStart').attr('placeholder', 'In\u00edcio');
  $('#omniYearEnd').attr('placeholder', 'Fim');

  // Guard: keep track of raw mode & dynamic clauses
  var rawMode = false;
  var dwClauses = [];
  var dwClauseSeq = 0;

  // Advanced network/CSV drawer (animated via CSS Grid wrapper)
  var advOpen = false;
  $(document).off('click.omniAdvToggle', '#omniToggleAdvanced').on('click.omniAdvToggle', '#omniToggleAdvanced', function() {
    advOpen = !advOpen;
    $('#omniAdvancedPanel').toggleClass('is-open', advOpen);
    $('#omniAdvancedChevron').toggleClass('is-rotated', advOpen);
  });

  // Simple vs Advanced search mode switcher (pure CSS 50/50 sliding thumb)
  function updateModeThumb() {
    var isAdv = $('#dwModeAdvBtn').hasClass('active');
    $('#dwSearchModeSeg').toggleClass('is-adv', isAdv);
  }

  function setSearchMode(mode, savePref) {
    var isAdv = mode === 'advanced';
    $('#dwLeftPane').toggleClass('is-advanced-mode', isAdv);
    $('#dwSearchModeSeg').toggleClass('is-adv', isAdv);
    $('#dwSearchModeSeg .bl-mode-btn').removeClass('active').attr('aria-selected', 'false');
    var $btn = isAdv ? $('#dwModeAdvBtn') : $('#dwModeSimpleBtn');
    $btn.addClass('active').attr('aria-selected', 'true');
    if (!isAdv && rawMode) {
      rawMode = false;
      $('#dwStructuredQueryWrap').show();
      $('#dwRawQueryWrap').hide();
      $('#dwToggleRawQuery').text('Editar string');
    }
    if (savePref !== false) {
      try { localStorage.setItem('bibliolatam_search_mode', isAdv ? 'advanced' : 'simple'); } catch (e) {}
    }
  }

  function syncClearQueryBtn() {
    var hasVal = $.trim($('#omniQuery').val() || '').length > 0;
    $('#dwClearQueryBtn').toggleClass('is-visible', hasVal);
  }
  $(document).off('input.dwClearQ', '#omniQuery').on('input.dwClearQ', '#omniQuery', syncClearQueryBtn);
  $(document).off('click.dwClearQ', '#dwClearQueryBtn').on('click.dwClearQ', '#dwClearQueryBtn', function() {
    $('#omniQuery').val('').trigger('input').trigger('change').focus();
    syncClearQueryBtn();
  });
  syncClearQueryBtn();

  try {
    var savedMode = localStorage.getItem('bibliolatam_search_mode') || 'simple';
    setSearchMode(savedMode, false);
  } catch (e) {
    setSearchMode('simple', false);
  }

  $(window).off('resize.blThumb').on('resize.blThumb', function() {
    requestAnimationFrame(updateModeThumb);
  });

  $(document).off('click.dwModeSeg', '#dwSearchModeSeg .bl-mode-btn').on('click.dwModeSeg', '#dwSearchModeSeg .bl-mode-btn', function() {
    setSearchMode($(this).attr('data-mode'), true);
  });

  // Animated CSS-Grid Accordions (Filtros / Opcoes / Arquivos locais)
  $(document).off('click.dwAccHead', '.dw-acc-head').on('click.dwAccHead', '.dw-acc-head', function() {
    $(this).closest('.dw-acc-sec').toggleClass('is-open');
  });

  // History drawer toggle (animated CSS-Grid wrapper)
  $(document).off('click.dwHistTgl', '#dwToggleHistoryBtn').on('click.dwHistTgl', '#dwToggleHistoryBtn', function() {
    var $wrap = $('#dwHistoryDrawerWrap');
    var willOpen = !$wrap.hasClass('is-open');
    $wrap.toggleClass('is-open', willOpen);
    $(this).toggleClass('is-active', willOpen);
  });

  // Internal 4-step router synced with topbar
  window.activateOmniInternalStep = function(sk) {
    $('.dw-step-view').removeClass('active');
    if (sk === '1') {
      insightsOpen = false;
      $('.dw-center-pane').removeClass('is-insights-view');
      $('#dwInsightsDrawer').removeClass('is-open');
      $('#dwToggleInsightsBtn').removeClass('is-active');
      $('#dwTabRecordsBtn').addClass('is-active');
      $('#dwStepWorkbench').addClass('active');
    } else if (sk === '2') {
      insightsOpen = false;
      $('.dw-center-pane').removeClass('is-insights-view');
      $('#dwInsightsDrawer').removeClass('is-open');
      $('#dwToggleInsightsBtn').removeClass('is-active');
      $('#dwTabRecordsBtn').addClass('is-active');
      $('#dwStepWorkbench').addClass('active');
      $('#dwAccFilters').addClass('is-open');
    } else if (sk === '3') {
      insightsOpen = false;
      $('.dw-center-pane').removeClass('is-insights-view');
      $('#dwInsightsDrawer').removeClass('is-open');
      $('#dwToggleInsightsBtn').removeClass('is-active');
      $('#dwTabRecordsBtn').addClass('is-active');
      $('#dwStepWorkbench').addClass('active');
    } else if (sk === '4') {
      $('#dwStepExport').addClass('active');
    }
  };

  function escapeAttr(s) {
    return String(s || '')
      .replace(/&/g, '&amp;')
      .replace(/"/g, '&quot;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;');
  }

  function splitTermListJs(str) {
    return String(str || '').split(/[,;\n]+/).map(function(x) { return $.trim(x); }).filter(Boolean);
  }

  function computeLiveFormula() {
    var q1 = $.trim($('#omniQuery').val() || '');
    var ands = [];
    var ors = [];
    var nots = [];
    dwClauses.forEach(function(c) {
      var v = $.trim(c.value || '');
      if (!v) return;
      if (c.op === 'AND') ands.push(v);
      else if (c.op === 'OR') ors.push(v);
      else if (c.op === 'NOT') nots.push(v);
    });
    var parts = [];
    if (q1) {
      if (ors.length > 0) {
        parts.push('(' + [q1].concat(splitTermListJs(ors.join(', '))).join(' OR ') + ')');
      } else {
        parts.push(q1);
      }
    } else if (ors.length > 0) {
      parts.push('(' + splitTermListJs(ors.join(', ')).join(' OR ') + ')');
    }
    ands.forEach(function(a) {
      var at = splitTermListJs(a);
      parts.push(at.length > 1 ? '(' + at.join(' OR ') + ')' : at[0]);
    });
    var built = parts.join(' AND ');
    if (nots.length > 0) {
      var nt = splitTermListJs(nots.join(', '));
      if (nt.length > 0) built = (built ? built + ' ' : '') + 'NOT (' + nt.join(' OR ') + ')';
    }
    return built;
  }

  function syncClausesToShiny(pushInputs) {
    var ands = [];
    var ors = [];
    var nots = [];
    dwClauses.forEach(function(c) {
      var v = $.trim(c.value || '');
      if (!v) return;
      if (c.op === 'AND') ands.push(v);
      else if (c.op === 'OR') ors.push(v);
      else if (c.op === 'NOT') nots.push(v);
    });

    var b2First = ands.length > 0 ? ands[0] : '';
    var extraAnds = ands.length > 1 ? ands.slice(1) : [];
    var synJoined = ors.join(', ');
    var excJoined = nots.join(', ');

    $('#omniBlock2And').val(b2First);
    $('#omniSynonyms').val(synJoined);
    $('#omniExcludeTerms').val(excJoined);

    var formula = computeLiveFormula();
    var $box = $('#dwLiveFormulaPreview');
    if (formula) {
      $box.text(formula).removeClass('is-empty');
    } else {
      $box.text('Digite um termo para montar a f\u00f3rmula...').addClass('is-empty');
    }

    if (pushInputs !== false && window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('omniBlock2And', b2First);
      Shiny.setInputValue('omniExtraAndBlocks', extraAnds);
      Shiny.setInputValue('omniSynonyms', synJoined);
      Shiny.setInputValue('omniExcludeTerms', excJoined);
    }
    if (typeof updateActiveFiltersBadge === 'function') {
      updateActiveFiltersBadge();
    }
  }

  function renderClauses(focusId) {
    var $wrap = $('#dwExtraQueryRows');
    $wrap.empty();
    dwClauses.forEach(function(c) {
      var opCls = c.op === 'OR' ? 'dw-clause-op op-or' : (c.op === 'NOT' ? 'dw-clause-op op-not' : 'dw-clause-op');
      var ph = c.op === 'AND'
        ? 'ex: avalia\u00e7\u00e3o, gest\u00e3o, SUS'
        : (c.op === 'OR' ? 'sin\u00f4nimos por v\u00edrgula' : 'ex: covid, veterin\u00e1ria');
      var rowHtml = '<div class="dw-clause-row" data-cid="' + c.id + '">'
        + '<span class="' + opCls + '">' + c.op + '</span>'
        + '<input type="text" class="form-control dw-clause-input" style="font-family:var(--font-sans);width:100%;"'
        + ' data-cid="' + c.id + '" value="' + escapeAttr(c.value) + '" placeholder="' + ph + '" autocomplete="off">'
        + '<button type="button" class="dw-clause-rm" data-cid="' + c.id + '" title="Remover bloco" aria-label="Remover"><svg class="bl-ico" width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M18 6 6 18"/><path d="m6 6 12 12"/></svg></button>'
        + '</div>';
      $wrap.append(rowHtml);
    });
    if (focusId) {
      $wrap.find('.dw-clause-input[data-cid="' + focusId + '"]').focus();
    }
  }

  function addClause(op, initialVal, focus) {
    dwClauseSeq += 1;
    var cid = 'cl_' + dwClauseSeq;
    dwClauses.push({ id: cid, op: op, value: initialVal || '' });
    renderClauses(focus ? cid : null);
    syncClausesToShiny(true);
    markSearchPending();
    return cid;
  }

  window._dwAppendSynonym = function(term) {
    var t = $.trim(term || '');
    if (!t) return;
    var orRow = null;
    for (var i = 0; i < dwClauses.length; i++) {
      if (dwClauses[i].op === 'OR') { orRow = dwClauses[i]; break; }
    }
    if (orRow) {
      orRow.value = $.trim(orRow.value) ? (orRow.value + ', ' + t) : t;
      renderClauses(null);
      syncClausesToShiny(true);
    } else {
      addClause('OR', t, false);
    }
    markSearchPending();
  };

  $(document).off('click.dwAddAnd', '#dwAddAndRowBtn').on('click.dwAddAnd', '#dwAddAndRowBtn', function() { addClause('AND', '', true); });
  $(document).off('click.dwAddOr', '#dwAddOrRowBtn').on('click.dwAddOr', '#dwAddOrRowBtn', function() { addClause('OR', '', true); });
  $(document).off('click.dwAddNot', '#dwAddNotRowBtn').on('click.dwAddNot', '#dwAddNotRowBtn', function() { addClause('NOT', '', true); });

  $(document).off('input.dwClauseIn', '.dw-clause-input').on('input.dwClauseIn', '.dw-clause-input', function() {
    var cid = $(this).attr('data-cid');
    var val = $(this).val();
    for (var i = 0; i < dwClauses.length; i++) {
      if (dwClauses[i].id === cid) { dwClauses[i].value = val; break; }
    }
    syncClausesToShiny(true);
    markSearchPending();
  });

  $(document).off('keydown.dwClauseEnter', '.dw-clause-input').on('keydown.dwClauseEnter', '.dw-clause-input', function(e) {
    if (e.key === 'Enter') {
      e.preventDefault();
      $('#omniSearchBtn').click();
    }
  });

  $(document).off('click.dwClauseRm', '.dw-clause-rm').on('click.dwClauseRm', '.dw-clause-rm', function() {
    var cid = $(this).attr('data-cid');
    dwClauses = dwClauses.filter(function(c) { return c.id !== cid; });
    renderClauses(null);
    syncClausesToShiny(true);
    markSearchPending();
  });

  // Structured vs raw boolean string view
  $(document).off('click.dwRawQ', '#dwToggleRawQuery').on('click.dwRawQ', '#dwToggleRawQuery', function() {
    rawMode = !rawMode;
    $('#dwStructuredQueryWrap').toggle(!rawMode);
    $('#dwRawQueryWrap').toggle(rawMode);
    $(this).text(rawMode ? 'Blocos' : 'Editar string');
    if (rawMode) {
      var built = computeLiveFormula();
      if (built) $('#omniRawQueryPreview').val(built);
    } else {
      var rawVal = $.trim($('#omniRawQueryPreview').val() || '');
      if (rawVal && !$.trim($('#omniQuery').val())) {
        $('#omniQuery').val(rawVal).trigger('input');
      }
    }
    if (window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('omniRawModeActive', rawMode);
      Shiny.setInputValue('omniRawQueryText', $('#omniRawQueryPreview').val() || '');
    }
  });

  $(document).off('input.dwRawTxt', '#omniRawQueryPreview').on('input.dwRawTxt', '#omniRawQueryPreview', function() {
    if (window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('omniRawQueryText', $(this).val() || '');
    }
    markSearchPending();
  });

  // Year quick chips
  $(document).off('click.dwYrChip', '.dw-yr-chip').on('click.dwYrChip', '.dw-yr-chip', function() {
    var span = $(this).attr('data-yr-span');
    var curYr = new Date().getFullYear();
    if (span === 'clear') {
      $('#omniYearStart').val('').trigger('change');
      $('#omniYearEnd').val('').trigger('change');
    } else {
      var n = parseInt(span, 10) || 5;
      $('#omniYearStart').val(curYr - n + 1).trigger('change');
      $('#omniYearEnd').val(curYr).trigger('change');
    }
    markSearchPending();
  });

  $(document).off('click.dwApiSyn', '#dwToggleApiSyntaxBtn').on('click.dwApiSyn', '#dwToggleApiSyntaxBtn', function() {
    $('#dwApiSyntaxBar').toggleClass('is-open');
  });

  // Smooth Animated & Resizable Left/Right Sidebars + Focus Mode
  var gridEl = document.getElementById('dwWorkbenchGrid');
  if (gridEl) {
    try {
      var lw = localStorage.getItem('bibliolatam_left_w');
      var rw = localStorage.getItem('bibliolatam_right_w');
      if (lw) gridEl.style.setProperty('--left-w', lw + 'px');
      if (rw) gridEl.style.setProperty('--right-w', rw + 'px');
    } catch (e) {}
  }

  function syncPaneButtonsUI() {
    if (!gridEl) return;
    var lc = gridEl.classList.contains('left-collapsed');
    var rc = gridEl.classList.contains('right-collapsed');
    $('#dwToggleLeftLbl').text(lc ? 'Abrir Busca' : 'Busca');
    $('#dwToggleLeftPaneBtn').toggleClass('is-active', !lc);
    $('#dwToggleRightLbl').text(rc ? 'Detalhes' : 'Ocultar');
    $('#dwToggleRightPaneBtn').toggleClass('is-active', !rc);
  }

  function setLeftCollapsed(val) {
    if (!gridEl) return;
    gridEl.classList.toggle('left-collapsed', !!val);
    syncPaneButtonsUI();
  }

  function setRightCollapsed(val) {
    if (!gridEl) return;
    gridEl.classList.toggle('right-collapsed', !!val);
    syncPaneButtonsUI();
  }

  var dwHadCorpus = false;
  setRightCollapsed(true);

  $(document).off('click.dwLeftMin', '#dwToggleLeftPaneBtn').on('click.dwLeftMin', '#dwToggleLeftPaneBtn', function() {
    if (!gridEl) return;
    setLeftCollapsed(!gridEl.classList.contains('left-collapsed'));
  });

  $(document).off('click.dwRightMin', '#dwToggleRightPaneBtn').on('click.dwRightMin', '#dwToggleRightPaneBtn', function() {
    if (!gridEl) return;
    var willOpen = gridEl.classList.contains('right-collapsed');
    if (willOpen && window.innerWidth < 1100) {
      setLeftCollapsed(true);
    }
    setRightCollapsed(!willOpen);
  });

  var insightsOpen = false;
  $(document).off('click.dwTabRecords', '#dwTabRecordsBtn').on('click.dwTabRecords', '#dwTabRecordsBtn', function() {
    insightsOpen = false;
    $('.dw-center-pane').removeClass('is-insights-view');
    $('#dwInsightsDrawer').removeClass('is-open');
    $('#dwToggleInsightsBtn').removeClass('is-active');
    $(this).addClass('is-active');
  });

  $(document).off('click.dwInsightsTgl', '#dwToggleInsightsBtn').on('click.dwInsightsTgl', '#dwToggleInsightsBtn', function() {
    insightsOpen = true;
    $('.dw-center-pane').addClass('is-insights-view');
    $('#dwInsightsDrawer').addClass('is-open');
    $(this).addClass('is-active');
    $('#dwTabRecordsBtn').removeClass('is-active');
  });

  // Clicking a row reveals the right inspector smoothly
  $(document).off('click.dwRowInspectOpen', '.dw-grid-table tbody tr[data-rid]').on('click.dwRowInspectOpen', '.dw-grid-table tbody tr[data-rid]', function() {
    if (!gridEl) return;
    if (gridEl.classList.contains('right-collapsed')) {
      if (window.innerWidth < 1100) setLeftCollapsed(true);
      setRightCollapsed(false);
    }
  });

  // Drag splitters (disables CSS transition during drag for instant 60fps response)
  var dragSide = null;
  $(document).off('mousedown.dwResize', '#dwResizerLeft, #dwResizerRight').on('mousedown.dwResize', '#dwResizerLeft, #dwResizerRight', function(e) {
    if (!gridEl || window.innerWidth <= 700) return;
    e.preventDefault();
    dragSide = (this.id === 'dwResizerLeft') ? 'left' : 'right';
    gridEl.classList.add('is-dragging-pane');
    $(this).addClass('is-dragging');
    document.body.style.cursor = 'col-resize';
  });

  $(document).off('dblclick.dwResize', '#dwResizerLeft, #dwResizerRight').on('dblclick.dwResize', '#dwResizerLeft, #dwResizerRight', function() {
    if (this.id === 'dwResizerLeft') setLeftCollapsed(true);
    else setRightCollapsed(true);
  });

  $(document).off('mousemove.dwResize').on('mousemove.dwResize', function(e) {
    if (!dragSide || !gridEl) return;
    var rect = gridEl.getBoundingClientRect();
    var cs = getComputedStyle(gridEl);
    var curLeft = gridEl.classList.contains('left-collapsed') ? 0 : (parseFloat(cs.getPropertyValue('--left-w')) || 316);
    var curRight = gridEl.classList.contains('right-collapsed') ? 0 : (parseFloat(cs.getPropertyValue('--right-w')) || 375);

    if (dragSide === 'left') {
      var maxL = Math.min(520, rect.width - curRight - 420);
      var newL = Math.max(240, Math.min(maxL, Math.round(e.clientX - rect.left)));
      gridEl.style.setProperty('--left-w', newL + 'px');
      try { localStorage.setItem('bibliolatam_left_w', String(newL)); } catch (err) {}
    } else {
      var maxR = Math.min(680, rect.width - curLeft - 420);
      var newR = Math.max(240, Math.min(maxR, Math.round(rect.right - e.clientX)));
      gridEl.style.setProperty('--right-w', newR + 'px');
      try { localStorage.setItem('bibliolatam_right_w', String(newR)); } catch (err) {}
    }
  });

  $(document).off('mouseup.dwResize').on('mouseup.dwResize', function() {
    if (!dragSide) return;
    dragSide = null;
    if (gridEl) gridEl.classList.remove('is-dragging-pane');
    $('.dw-resizer').removeClass('is-dragging');
    document.body.style.cursor = '';
  });

  // Source Pills <-> canonical omniSources checkboxGroupInput + Scope Presets + dynamic per-source sub-configs
  var dwSubcfgExpanded = false;

  function expandSubcfgCard($card) {
    if ($card && $card.length) {
      $card.removeClass('is-collapsed');
    }
  }

  function setSubcfgPanelOpen(open) {
    dwSubcfgExpanded = !!open;
    var hasAny = parseInt($('#dwActiveSubcfgCount').text(), 10) > 0;
    $('#dwSourceSubconfigsWrap').toggleClass('is-open', dwSubcfgExpanded && hasAny);
    $('#dwToggleSubconfigsBtn').toggleClass('is-open', dwSubcfgExpanded && hasAny);
  }

  function updateSubcfgSummaries() {
    var nSci = $('#omniScieloCollections input[type="checkbox"]:checked').length;
    var sciTxt = nSci + (nSci === 1 ? ' cole\u00e7\u00e3o' : ' cole\u00e7\u00f5es');
    if ($('#omniEnrichCR').is(':checked')) sciTxt += ' + CR';
    $('#dwScieloSummaryTag').text(sciTxt);

    var customIssn = $.trim($('#omniSpellIssns').val() || '');
    if (customIssn.length > 0) {
      $('#dwSpellSummaryTag').text('ISSNs custom');
    } else {
      var nSp = $('#omniSpellAreas input[type="checkbox"]:checked').length;
      $('#dwSpellSummaryTag').text(nSp === 3 ? '3 \u00e1reas (60)' : (nSp + (nSp === 1 ? ' \u00e1rea' : ' \u00e1reas')));
    }

    var deg = $('#omniBdtdDegree').val() || 'all';
    var degTxt = deg === 'doctoralThesis' ? 'S\u00f3 Doutorado' : (deg === 'masterThesis' ? 'S\u00f3 Mestrado' : 'Teses + Diss.');
    $('#dwBdtdSummaryTag').text(degTxt);
  }

  function updateActiveFiltersBadge() {
    var fltCnt = 0;
    fltCnt += $('#omniDocTypeFilter input[type="checkbox"]:checked').length;
    if ($('#omniRequireDoi').is(':checked')) fltCnt += 1;
    if ($('#omniRequireAbstract').is(':checked')) fltCnt += 1;
    if ($('#omniRequireCR').is(':checked')) fltCnt += 1;
    $('#dwActiveFiltersBadge').text(fltCnt).toggleClass('is-zero', fltCnt === 0);

    var advCnt = fltCnt;
    dwClauses.forEach(function(c) { if ($.trim(c.value || '')) advCnt += 1; });
    if ($('#omniAsciiKeywords').is(':checked')) advCnt += 1;
    if ($('#omniEnrichCR').is(':checked')) advCnt += 1;
    if ($('#omniOpenAlexOA').is(':checked')) advCnt += 1;
    $('#dwAdvCountBadge').text(advCnt).toggleClass('is-zero', advCnt === 0);
  }

  function detectScopeFromSelection(selected) {
    var s = selected.slice().sort().join(',');
    if (s === 'bdtd,lareferencia,oasisbr,scielo') return 'all';
    if (s === 'dialnet,scielo,spell') return 'articles';
    if (s === 'bdtd,oasisbr,teseo') return 'theses';
    return 'custom';
  }

  function syncScopeButtons(scope) {
    $('#dwScopePresetSeg .dw-scope-btn').removeClass('active');
    if (scope === 'all' || scope === 'articles' || scope === 'theses') {
      $('#dwScopePresetSeg .dw-scope-btn[data-scope="' + scope + '"]').addClass('active');
    }
  }

  function syncConnectorsToShiny(pushInputs) {
    var selected = [];
    $('#dwSourcePillsWrap .dw-src-pill.is-checked').each(function() {
      selected.push($(this).attr('data-src'));
    });
    $('#omniSources input[type="checkbox"]').each(function() {
      $(this).prop('checked', selected.indexOf($(this).val()) !== -1);
    });
    $('#omniSelectedSourcesCount').text(selected.length);

    var hasScielo = selected.indexOf('scielo') !== -1;
    var hasSpell = selected.indexOf('spell') !== -1;
    var hasBdtd = selected.indexOf('bdtd') !== -1;
    var hasDialnet = selected.indexOf('dialnet') !== -1;
    var hasTeseo = selected.indexOf('teseo') !== -1;
    var hasOpenAlex = hasDialnet || hasTeseo;

    $('#dwCondScielo').toggle(hasScielo);
    $('#dwCondSpell').toggle(hasSpell);
    $('#dwCondBdtd').toggle(hasBdtd);
    $('#dwCondOpenAlex').toggle(hasOpenAlex);
    $('#dwCondDialnetTypeRow').toggle(hasDialnet);
    $('#dwCondTeseoNote').toggle(hasTeseo);
    $('#dwOpenAlexCardTitle').text(hasDialnet && hasTeseo ? 'Dialnet & TESEO' : (hasDialnet ? 'Dialnet' : 'TESEO'));

    var activeCfg = (hasScielo ? 1 : 0) + (hasSpell ? 1 : 0) + (hasBdtd ? 1 : 0) + (hasOpenAlex ? 1 : 0);
    $('#dwActiveSubcfgCount').text(activeCfg);
    $('#dwToggleSubconfigsBtn').toggle(activeCfg > 0);
    $('#dwSourceSubconfigsWrap').toggleClass('is-open', dwSubcfgExpanded && activeCfg > 0);

    if (pushInputs !== false && window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('omniSources', selected);
    }
  }

  $(document).off('click.dwSrcGear', '.dw-src-gear').on('click.dwSrcGear', '.dw-src-gear', function(e) {
    e.preventDefault();
    e.stopPropagation();
    var $pill = $(this).closest('.dw-src-pill');
    if (!$pill.hasClass('is-checked')) {
      $pill.addClass('is-checked');
      syncConnectorsToShiny(true);
      syncScopeButtons(detectScopeFromSelection($('#dwSourcePillsWrap .dw-src-pill.is-checked').map(function() { return $(this).attr('data-src'); }).get()));
      markSearchPending();
    }
    var tgt = $(this).attr('data-target');
    setSubcfgPanelOpen(true);
    var $card = tgt ? $(tgt) : $();
    if ($card.length) {
      expandSubcfgCard($card);
      if ($card[0] && typeof $card[0].scrollIntoView === 'function') {
        $card[0].scrollIntoView({ behavior: 'smooth', block: 'nearest' });
      }
    }
  });

  $(document).off('click.dwSrcPill', '#dwSourcePillsWrap .dw-src-pill').on('click.dwSrcPill', '#dwSourcePillsWrap .dw-src-pill', function(e) {
    if ($(e.target).closest('.dw-src-gear').length > 0) return;
    var $pill = $(this);
    var willCheck = !$pill.hasClass('is-checked');
    $pill.toggleClass('is-checked', willCheck);
    var v = $pill.attr('data-src');
    if (willCheck) {
      var tgt = v === 'scielo' ? '#dwCondScielo' : (v === 'spell' ? '#dwCondSpell' : (v === 'bdtd' ? '#dwCondBdtd' : ((v === 'dialnet' || v === 'teseo') ? '#dwCondOpenAlex' : '')));
      if (tgt && dwSubcfgExpanded) expandSubcfgCard($(tgt));
    }
    syncConnectorsToShiny(true);
    var curSel = $('#dwSourcePillsWrap .dw-src-pill.is-checked').map(function() { return $(this).attr('data-src'); }).get();
    syncScopeButtons(detectScopeFromSelection(curSel));
    markSearchPending();
  });

  $(document).off('click.dwScopeBtn', '#dwScopePresetSeg .dw-scope-btn').on('click.dwScopeBtn', '#dwScopePresetSeg .dw-scope-btn', function() {
    var scope = $(this).attr('data-scope');
    syncScopeButtons(scope);
    var targetSrcs = scope === 'articles'
      ? ['scielo', 'spell', 'dialnet']
      : (scope === 'theses' ? ['bdtd', 'teseo', 'oasisbr'] : ['scielo', 'bdtd', 'oasisbr', 'lareferencia']);
    $('#dwSourcePillsWrap .dw-src-pill').each(function() {
      $(this).toggleClass('is-checked', targetSrcs.indexOf($(this).attr('data-src')) !== -1);
    });
    syncConnectorsToShiny(true);
    if (window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('omniScopePreset', scope, { priority: 'event' });
    }
    markSearchPending();
  });

  $(document).off('click.dwTglSubcfg', '#dwToggleSubconfigsBtn').on('click.dwTglSubcfg', '#dwToggleSubconfigsBtn', function() {
    setSubcfgPanelOpen(!dwSubcfgExpanded);
  });

  $(document).off('click.dwSubcfgHead', '.dw-subcfg-head').on('click.dwSubcfgHead', '.dw-subcfg-head', function() {
    var $card = $(this).closest('.dw-subcfg-card');
    $card.toggleClass('is-collapsed');
  });

  $(document).off('click.dwSrcAll', '#dwSrcAllBtn').on('click.dwSrcAll', '#dwSrcAllBtn', function() {
    $('#dwSourcePillsWrap .dw-src-pill').addClass('is-checked');
    expandSubcfgCard($('.dw-subcfg-card'));
    syncConnectorsToShiny(true);
    syncScopeButtons('custom');
    markSearchPending();
  });

  $(document).off('click.dwSrcNone', '#dwSrcNoneBtn').on('click.dwSrcNone', '#dwSrcNoneBtn', function() {
    $('#dwSourcePillsWrap .dw-src-pill').removeClass('is-checked');
    syncConnectorsToShiny(true);
    syncScopeButtons('custom');
    markSearchPending();
  });

  // Pending state indicator when parameters change
  var dirtyArmed = false;
  setTimeout(function() { dirtyArmed = true; }, 700);
  function markSearchPending() {
    if (!dirtyArmed) return;
    $('#omniSearchBtn').addClass('dw-btn-pending');
    $('#dwSyncStateText').text('Altera\u00e7\u00f5es pendentes');
  }

  $(document).off('input.dwDirty change.dwDirty', '#omniQuery, #omniBlock2And, #omniSynonyms, #omniFieldScope, #omniYearStart, #omniYearEnd, #omniLimit, #omniExpandLang, #omniEnrichCR, #omniScieloCollections input, #omniSpellAreas input, #omniSpellIssns, #omniBdtdDegree, #omniOpenAlexOA, #omniDialnetType, #omniDocTypeFilter input, #omniLanguageFilter input, #omniRequireDoi, #omniRequireAbstract, #omniRequireCR, #omniAsciiKeywords, #omniDeduplicate, #omniNormalizeAuthors')
    .on('input.dwDirty change.dwDirty', '#omniQuery, #omniBlock2And, #omniSynonyms, #omniFieldScope, #omniYearStart, #omniYearEnd, #omniLimit, #omniExpandLang, #omniEnrichCR, #omniScieloCollections input, #omniSpellAreas input, #omniSpellIssns, #omniBdtdDegree, #omniOpenAlexOA, #omniDialnetType, #omniDocTypeFilter input, #omniLanguageFilter input, #omniRequireDoi, #omniRequireAbstract, #omniRequireCR, #omniAsciiKeywords, #omniDeduplicate, #omniNormalizeAuthors', function() {
      if (this.id === 'omniQuery') syncClausesToShiny(false);
      updateSubcfgSummaries();
      updateActiveFiltersBadge();
      markSearchPending();
    });

  syncConnectorsToShiny(true);
  updateSubcfgSummaries();
  updateActiveFiltersBadge();
  syncClausesToShiny(false);

  // =========================================================================
  // Single Floating Progress Card + Live Source Trail + Skeleton Shimmer
  // =========================================================================
  var blProgActive = false;
  var blProgSawShinyBar = false;
  var blProgHideTimer = null;
  var blProgFallbackTimer = null;
  var blProgIssues = [];
  var blProgSeenKeys = {};
  var blProgSources = [];
  var blProgSourceIdx = {};
  var blProgLastText = '';
  var blProgLastPct = 0;

  function blProgSetSkeleton(show) {
    $('#blSkeletonOverlay').toggleClass('is-visible', !!show);
  }

  function blProgUpsertSource(srcName, st) {
    var code = String(srcName || '').toUpperCase();
    if (!code) return;
    if (typeof blProgSourceIdx[code] === 'number') {
      blProgSources[blProgSourceIdx[code]].status = st;
    } else {
      blProgSourceIdx[code] = blProgSources.length;
      blProgSources.push({ name: code, status: st });
    }
  }

  function blProgRenderStepsHtml() {
    if (!blProgSources || blProgSources.length === 0) return '';
    var out = '<div class="bl-prog-steps">';
    blProgSources.forEach(function(s) {
      var st = s.status || 'running';
      var mark = '<span class="bl-prog-step-dot"></span>';
      if (st === 'ok') {
        mark = '<svg class="bl-ico" width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"><path d="M20 6 9 17l-5-5"/></svg>';
      } else if (st === 'warn') {
        mark = '<svg class="bl-ico" width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"><path d="M12 8v5m0 3.5h.01"/></svg>';
      } else if (st === 'error') {
        mark = '<svg class="bl-ico" width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.5" stroke-linecap="round"><path d="M18 6 6 18M6 6l12 12"/></svg>';
      }
      out += '<span class="bl-prog-step is-' + st + '">' + mark + '<span>' + escapeAttr(s.name) + '</span></span>';
    });
    out += '</div>';
    return out;
  }

  function blProgRenderCard(state, title, sub, issues, pctVal) {
    var $st = $('#blProgressStack');
    if (state === 'hidden') {
      $st.removeClass('is-visible');
      return;
    }
    if (state === 'running') {
      if (blProgHideTimer) { clearTimeout(blProgHideTimer); blProgHideTimer = null; }
      if (blProgFallbackTimer) { clearTimeout(blProgFallbackTimer); blProgFallbackTimer = null; }
    }

    var ico = '<span class="bl-prog-matrix" aria-hidden="true"><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i></span>';
    if (state === 'ok') {
      ico = '<svg class="bl-ico" width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="none"><circle cx="12" cy="12" r="10" fill="var(--bl-success)"/><path d="m8.2 12.2 2.5 2.5 5.2-5.4" stroke="#ffffff" stroke-width="2.3" stroke-linecap="round" stroke-linejoin="round"/></svg>';
    } else if (state === 'warn') {
      ico = '<svg class="bl-ico" width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="none"><circle cx="12" cy="12" r="10" fill="var(--bl-warn)"/><path d="M12 8v5m0 3.5h.01" stroke="#ffffff" stroke-width="2.3" stroke-linecap="round"/></svg>';
    } else if (state === 'error') {
      ico = '<svg class="bl-ico" width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="none"><circle cx="12" cy="12" r="10" fill="var(--bl-danger)"/><path d="m9 9 6 6m0-6-6 6" stroke="#ffffff" stroke-width="2.3" stroke-linecap="round"/></svg>';
    }

    var barPct = typeof pctVal === 'number' ? Math.max(4, Math.min(100, pctVal)) : (state === 'running' ? blProgLastPct : 100);
    var barHtml = state === 'running'
      ? '<div class="bl-prog-bar-track"><div class="bl-prog-bar-fill" style="width:' + barPct + '%;"></div></div>'
      : '';

    var stepsHtml = blProgRenderStepsHtml();

    var issuesHtml = '';
    if (state !== 'running' && issues && issues.length > 0) {
      issuesHtml = '<div class="bl-prog-issues">';
      issues.forEach(function(it) {
        var tone = it.status === 'error' ? 'is-danger' : 'is-warn';
        issuesHtml += '<span class="bl-soft-badge ' + tone + '">' + escapeAttr(it.label) + '</span>';
      });
      issuesHtml += '</div>';
    }

    var actionBtn = '';
    if (state === 'warn' || state === 'error') {
      actionBtn = '<button type="button" class="bl-prog-action">Ver log</button>'
        + '<button type="button" class="bl-prog-dismiss" title="Fechar">&times;</button>';
    } else if (state === 'ok') {
      actionBtn = '<button type="button" class="bl-prog-dismiss" title="Fechar">&times;</button>';
    }

    var html = '<div class="bl-prog-card is-' + state + '">'
      + '<div class="bl-prog-card-main">'
      + ico
      + '<div class="bl-prog-card-text">'
      + '<span class="bl-prog-card-title">' + escapeAttr(title) + '</span>'
      + '<span class="bl-prog-card-sub">' + escapeAttr(sub) + '</span>'
      + '</div>'
      + '<div class="bl-prog-card-actions">' + actionBtn + '</div>'
      + '</div>'
      + barHtml
      + stepsHtml
      + issuesHtml
      + '</div>';

    $st.html(html).addClass('is-visible');
  }

  window._blProgHide = function() {
    if (blProgHideTimer) { clearTimeout(blProgHideTimer); blProgHideTimer = null; }
    if (blProgFallbackTimer) { clearTimeout(blProgFallbackTimer); blProgFallbackTimer = null; }
    blProgActive = false;
    blProgSawShinyBar = false;
    blProgSetSkeleton(false);
    blProgRenderCard('hidden', '', '', []);
  };

  $(document).off('click.blProgAct', '.bl-prog-action').on('click.blProgAct', '.bl-prog-action', function() {
    $('#omniShowDiagBtn').click();
  });
  $(document).off('click.blProgDis', '.bl-prog-dismiss').on('click.blProgDis', '.bl-prog-dismiss', function() {
    window._blProgHide();
  });

  window._blProgStart = function() {
    if (blProgHideTimer) { clearTimeout(blProgHideTimer); blProgHideTimer = null; }
    if (blProgFallbackTimer) { clearTimeout(blProgFallbackTimer); blProgFallbackTimer = null; }
    blProgActive = true;
    blProgSawShinyBar = false;
    blProgIssues = [];
    blProgSeenKeys = {};
    blProgSources = [];
    blProgSourceIdx = {};
    blProgLastText = '';
    blProgLastPct = 6;
    blProgSetSkeleton(true);
    blProgRenderCard('running', 'Iniciando busca...', 'Preparando fontes selecionadas', [], 6);
  };

  function blProgFinish(opt) {
    if (blProgHideTimer) { clearTimeout(blProgHideTimer); blProgHideTimer = null; }
    if (blProgFallbackTimer) { clearTimeout(blProgFallbackTimer); blProgFallbackTimer = null; }
    blProgActive = false;
    blProgSawShinyBar = false;
    blProgSetSkeleton(false);
    var status = (opt && opt.status) ? opt.status : '';
    var count = (opt && typeof opt.count === 'number') ? opt.count : null;
    var msg = (opt && opt.message) ? String(opt.message) : '';

    // Mark any still-running source step as finished if overall search succeeded
    blProgSources.forEach(function(s) {
      if (s.status === 'running') {
        s.status = (status === 'error') ? 'error' : 'ok';
      }
    });

    if (status === 'error') {
      blProgRenderCard('error', 'Erro na busca', msg || 'Falha na consulta', blProgIssues, 100);
      return;
    }
    if (status === 'empty') {
      blProgRenderCard('warn', 'Nenhum resultado encontrado', 'Tente termos mais amplos', blProgIssues, 100);
      if (blProgIssues.length === 0) {
        blProgHideTimer = setTimeout(function() { window._blProgHide(); }, 3400);
      }
      return;
    }
    if (blProgIssues.length > 0) {
      var hasErr = blProgIssues.some(function(x) { return x.status === 'error'; });
      var prefix = (count !== null && count > 0) ? (count + ' registros \u00b7 ') : '';
      blProgRenderCard(
        hasErr ? 'error' : 'warn',
        hasErr ? 'Busca conclu\u00edda com avisos' : 'Conclu\u00edda (fontes sem retorno)',
        prefix + blProgIssues.length + (blProgIssues.length === 1 ? ' alerta' : ' alertas'),
        blProgIssues,
        100
      );
    } else {
      var okSub = (count !== null && count > 0) ? (count + ' registros carregados') : '100% conclu\u00eddo';
      blProgRenderCard('ok', 'Busca conclu\u00edda', okSub, [], 100);
      blProgHideTimer = setTimeout(function() { window._blProgHide(); }, 2500);
    }
  }

  var blProgLastTitle = 'Consultando bases...';

  function blScanShinyProgress() {
    var $p = $('.shiny-progress-notification');
    if ($p.length === 0) {
      // Only trigger debounced fallback finish AFTER Shiny's bar actually appeared and then left
      if (blProgActive && blProgSawShinyBar && !blProgFallbackTimer) {
        blProgFallbackTimer = setTimeout(function() {
          blProgFallbackTimer = null;
          if (blProgActive && $('.shiny-progress-notification').length === 0) {
            blProgFinish();
          }
        }, 400);
      }
      return;
    }

    blProgSawShinyBar = true;
    if (blProgFallbackTimer) { clearTimeout(blProgFallbackTimer); blProgFallbackTimer = null; }

    var pct = blProgLastPct;
    var barEl = $p.find('.progress-bar').last().get(0);
    if (barEl && barEl.style && barEl.style.width) {
      var parsed = parseFloat(barEl.style.width);
      if (!isNaN(parsed)) pct = Math.max(6, Math.min(99, Math.round(parsed)));
    }
    blProgLastPct = pct;

    var detail = $.trim($p.find('.progress-detail').last().text() || '');
    if (!detail || detail === blProgLastText) return;
    blProgLastText = detail;

    if (detail.indexOf('BLSTEP::') === 0) {
      var parts = detail.split('::');
      var key = parts[1] || 'step';
      var st = parts[2] || 'running';
      var lbl = parts[3] || 'Buscando registros...';

      if (key.indexOf('src_') === 0) {
        blProgUpsertSource(key.slice(4), st);
      }

      if (st === 'warn' || st === 'error') {
        if (!blProgSeenKeys[key + '_' + st]) {
          blProgSeenKeys[key + '_' + st] = true;
          blProgIssues.push({
            key: key,
            status: st,
            label: lbl
          });
        }
      }

      if (st === 'running') {
        blProgLastTitle = lbl.replace(/\.+$/, '...');
        blProgRenderCard('running', blProgLastTitle, pct + '% conclu\u00eddo', blProgIssues, pct);
      } else if (key.indexOf('src_') === 0) {
        // Keep card steady between one source finishing and the next starting!
        var doneName = key.slice(4).toUpperCase();
        var subMsg = (st === 'ok')
          ? (doneName + ' conclu\u00eddo \u00b7 ' + pct + '%')
          : (doneName + (st === 'warn' ? ' sem resultados \u00b7 ' : ' com erro \u00b7 ') + pct + '%');
        blProgRenderCard('running', blProgLastTitle, subMsg, blProgIssues, pct);
      } else if (key === 'dedup') {
        blProgRenderCard('running', 'Removendo duplicatas...', pct + '% conclu\u00eddo', blProgIssues, pct);
      } else if (key === 'finalize') {
        blProgRenderCard('running', 'Preparando tabela...', '98% conclu\u00eddo', blProgIssues, 98);
      }
    }
  }

  if (typeof MutationObserver !== 'undefined') {
    var blProgObs = new MutationObserver(function() { blScanShinyProgress(); });
    blProgObs.observe(document.body, { childList: true, subtree: true, characterData: true, attributes: true, attributeFilter: ['style'] });
  }

  $(document).off('click.dwClearDirty', '#omniSearchBtn').on('click.dwClearDirty', '#omniSearchBtn', function() {
    $(this).removeClass('dw-btn-pending');
    $('#dwSyncStateText').text('Buscando...');
    if ($.trim($('#omniQuery').val() || '') || (rawMode && $.trim($('#omniRawQueryPreview').val() || ''))) {
      window._blProgStart();
    }
  });

  // Enter key triggers search
  $(document).off('keydown.omniEnter', '#omniQuery').on('keydown.omniEnter', '#omniQuery', function(e) {
    if (e.key === 'Enter') {
      e.preventDefault();
      $('#omniSearchBtn').click();
    }
  });

  function selectRowByOffset(delta) {
    var rows = $('.dw-grid-table tbody tr[data-rid]');
    if (rows.length === 0) return;
    var currIdx = rows.index($('.dw-grid-table tbody tr.is-selected'));
    var nextIdx = currIdx < 0 ? 0 : Math.max(0, Math.min(rows.length - 1, currIdx + delta));
    var $tgt = $(rows.get(nextIdx));
    var rid = $tgt.attr('data-rid');
    if (rid && window.Shiny) Shiny.setInputValue('omniSelectRow', rid, { priority: 'event' });
    if ($tgt[0] && typeof $tgt[0].scrollIntoView === 'function') {
      $tgt[0].scrollIntoView({ behavior: 'smooth', block: 'nearest' });
    }
  }

  // Row navigation via keyboard Up/Down arrows uses selectRowByOffset()

  $(document).off('click.dwExpandInsp', '#dwExpandInspectorBtn').on('click.dwExpandInsp', '#dwExpandInspectorBtn', function() {
    var rid = $('.dw-grid-table tbody tr.is-selected').attr('data-rid') || $('#dwSideSheetRoot').attr('data-rid');
    if (rid && window.Shiny) Shiny.setInputValue('omniInspectRow', rid, { priority: 'event' });
  });

  // Keyboard PRISMA screening (ArrowUp, ArrowDown, I, M, E)
  $(document).off('keydown.dwScreenNav').on('keydown.dwScreenNav', function(e) {
    var tag = (document.activeElement && document.activeElement.tagName) || '';
    if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
    if (!$('#dwStepWorkbench').hasClass('active')) return;

    if (e.key === 'ArrowDown') {
      e.preventDefault();
      selectRowByOffset(1);
    } else if (e.key === 'ArrowUp') {
      e.preventDefault();
      selectRowByOffset(-1);
    } else if (e.key === 'i' || e.key === 'I') {
      $('#omniSideIncludeBtn').click();
    } else if (e.key === 'm' || e.key === 'M') {
      $('#omniSideMaybeBtn').click();
    } else if (e.key === 'e' || e.key === 'E') {
      $('#omniSideExcludeBtn').click();
    }
  });

  // Custom Shiny Message Handlers
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('blSyncSideDecision', function(st) {
      $('#omniSideIncludeBtn, #omniSideMaybeBtn, #omniSideExcludeBtn').removeClass('is-active');
      if (st === 'inc') $('#omniSideIncludeBtn').addClass('is-active');
      else if (st === 'may') $('#omniSideMaybeBtn').addClass('is-active');
      else if (st === 'exc') $('#omniSideExcludeBtn').addClass('is-active');
    });
    Shiny.addCustomMessageHandler('blCorpusPresence', function(hasCorpus) {
      var active = !!hasCorpus;
      $('.dw-corpus-only-ctrl').toggle(active);
      if (!active) {
        setRightCollapsed(true);
        if (insightsOpen) {
          insightsOpen = false;
          $('.dw-center-pane').removeClass('is-insights-view');
          $('#dwInsightsDrawer').removeClass('is-open');
          $('#dwToggleInsightsBtn').removeClass('is-active');
          $('#dwTabRecordsBtn').addClass('is-active');
        }
      } else if (!dwHadCorpus) {
        setLeftCollapsed(true);
        setRightCollapsed(true);
      }
      dwHadCorpus = active;
    });
    Shiny.addCustomMessageHandler('blAutoFocusGrid', function(_msg) {
      blProgSetSkeleton(false);
      setLeftCollapsed(true);
      setRightCollapsed(true);
    });
    Shiny.addCustomMessageHandler('blSearchDone', function(payload) {
      $('#dwSyncStateText').text('Pronto');
      blProgFinish(payload || {});
    });
    Shiny.addCustomMessageHandler('blClickElement', function(elId) {
      var el = document.getElementById(elId);
      if (el) el.click();
    });
    Shiny.addCustomMessageHandler('blOpenImportStep', function(_msg) {
      if (window.setBibliolatamStep) window.setBibliolatamStep('import');
    });
    Shiny.addCustomMessageHandler('blUpdateHistoryBadge', function(n) {
      $('#dwHistoryCountBadge').text(n);
    });
    Shiny.addCustomMessageHandler('blRestoreSidebarState', function(st) {
      if (!st || typeof st !== 'object') return;
      if (Array.isArray(st.sources)) {
        $('#dwSourcePillsWrap .dw-src-pill').each(function() {
          $(this).toggleClass('is-checked', st.sources.indexOf($(this).attr('data-src')) !== -1);
        });
        syncConnectorsToShiny(false);
      }
      if (st.scope_preset) {
        syncScopeButtons(st.scope_preset);
      } else if (Array.isArray(st.sources)) {
        syncScopeButtons(detectScopeFromSelection(st.sources));
      }
      if (typeof st.query === 'string') {
        $('#omniQuery').val(st.query);
      }
      dwClauses = [];
      dwClauseSeq = 0;
      if (st.block2_and && $.trim(st.block2_and)) {
        dwClauseSeq += 1;
        dwClauses.push({ id: 'cl_' + dwClauseSeq, op: 'AND', value: st.block2_and });
      }
      if (Array.isArray(st.extra_and_blocks)) {
        st.extra_and_blocks.forEach(function(blk) {
          if ($.trim(blk)) {
            dwClauseSeq += 1;
            dwClauses.push({ id: 'cl_' + dwClauseSeq, op: 'AND', value: blk });
          }
        });
      }
      if (st.synonyms && $.trim(st.synonyms)) {
        dwClauseSeq += 1;
        dwClauses.push({ id: 'cl_' + dwClauseSeq, op: 'OR', value: st.synonyms });
      }
      if (st.exclude_terms && $.trim(st.exclude_terms)) {
        dwClauseSeq += 1;
        dwClauses.push({ id: 'cl_' + dwClauseSeq, op: 'NOT', value: st.exclude_terms });
      }
      renderClauses(null);
      syncClausesToShiny(false);
      var wantRaw = !!st.raw_mode;
      rawMode = wantRaw;
      $('#dwStructuredQueryWrap').toggle(!rawMode);
      $('#dwRawQueryWrap').toggle(rawMode);
      $('#dwToggleRawQuery').text(rawMode ? 'Blocos' : 'Editar string');
      if (typeof st.raw_query === 'string') $('#omniRawQueryPreview').val(st.raw_query);
      if (typeof st.thesaurus_text === 'string') $('#omniThesaurusInput').val(st.thesaurus_text);
      if (dwClauses.length > 0 || wantRaw) {
        setSearchMode('advanced', false);
      }
      updateSubcfgSummaries();
      updateActiveFiltersBadge();
      $('#omniSearchBtn').removeClass('dw-btn-pending');
      $('#dwSyncStateText').text('Sess\u00e3o restaurada');
    });
  }

  // Animated Popover Menu (Reference Image 2)
  $(document).off('click.dwDataMenuBtn', '#dwDataMenuBtn').on('click.dwDataMenuBtn', '#dwDataMenuBtn', function(e) {
    e.stopPropagation();
    var willOpen = !$('#dwDataMenuPopover').hasClass('is-open');
    $('#dwDataMenuPopover').toggleClass('is-open', willOpen);
    $(this).toggleClass('is-open', willOpen);
  });
  $(document).off('click.dwDataMenuClose').on('click.dwDataMenuClose', function(e) {
    if (!$(e.target).closest('.bl-menu-wrap').length) {
      $('#dwDataMenuPopover').removeClass('is-open');
      $('#dwDataMenuBtn').removeClass('is-open');
    }
  });
  $(document).off('keydown.dwDataMenuEsc').on('keydown.dwDataMenuEsc', function(e) {
    if (e.key === 'Escape') {
      $('#dwDataMenuPopover').removeClass('is-open');
      $('#dwDataMenuBtn').removeClass('is-open');
    }
  });
  $(document).off('click.dwDataMenuItem', '#dwDataMenuPopover .bl-menu-item').on('click.dwDataMenuItem', '#dwDataMenuPopover .bl-menu-item', function() {
    $('#dwDataMenuPopover').removeClass('is-open');
    $('#dwDataMenuBtn').removeClass('is-open');
  });

  // Viewport- & scroller-clamped instant hover tooltips
  $(document).off('mouseenter.blHelpTip focusin.blHelpTip', '.bl-help-badge, .bl-field-check')
    .on('mouseenter.blHelpTip focusin.blHelpTip', '.bl-help-badge, .bl-field-check', function() {
      var tip = $(this).find('.bl-help-tooltip').get(0);
      if (!tip) return;
      tip.classList.remove('bl-tip-bottom');
      tip.style.transform = 'translateX(-50%)';
      tip.style.setProperty('--bl-arrow-dx', '0px');
      var scroller = $(this).closest('.dw-right-scroll, .dw-left-scroll').get(0);
      var bounds = scroller
        ? scroller.getBoundingClientRect()
        : { top: 0, left: 0, right: window.innerWidth };
      var rect = tip.getBoundingClientRect();
      if (rect.top < bounds.top + 8) {
        tip.classList.add('bl-tip-bottom');
      }
      var dx = 0;
      var pad = 10;
      if (rect.left < bounds.left + pad) {
        dx = (bounds.left + pad) - rect.left;
      } else if (rect.right > bounds.right - pad) {
        dx = (bounds.right - pad) - rect.right;
      }
      if (dx !== 0) {
        var rdx = Math.round(dx);
        tip.style.transform = 'translateX(calc(-50% + ' + rdx + 'px))';
        tip.style.setProperty('--bl-arrow-dx', rdx + 'px');
      }
    });

  $(document).off('click.blHelpTip', '.bl-help-badge, .bl-field-check')
    .on('click.blHelpTip', '.bl-help-badge, .bl-field-check', function(e) {
      e.preventDefault();
      e.stopPropagation();
    });
});
