/* ==========================================================================
   bibliolatam Shell Controller (Theme, Root Zoom Stepper, Topbar Routing)
   ========================================================================== */

$(document).ready(function() {
  // Restore saved light/dark theme
  try {
    var savedTheme = localStorage.getItem('bibliolatam_theme') || 'light';
    if (savedTheme === 'dark') {
      document.documentElement.setAttribute('data-theme', 'dark');
    }
  } catch (e) {}

  // Font scale / Zoom stepper for laptop readability (80% - 140% in 10% steps)
  function applyDwZoom(z) {
    var num = parseFloat(z);
    if (isNaN(num)) num = 1;
    num = Math.max(0.80, Math.min(1.40, Math.round(num * 100) / 100));
    window._dwZoom = num;
    document.documentElement.style.setProperty('--bl-zoom', String(num));
    document.documentElement.style.setProperty('--dw-zoom', String(num));
    document.documentElement.style.setProperty('font-size', (14 * num).toFixed(2) + 'px', 'important');
    $('.dw-zoom-btn').removeClass('active');
    if (num < 0.99) $('#dwFontDec').addClass('active');
    else if (num > 1.01) $('#dwFontInc').addClass('active');
    else $('#dwFontReset').addClass('active');
    $('#dwFontReset').text(Math.abs(num - 1) < 0.01 ? 'A' : (Math.round(num * 100) + '%'));
    $('#dwFontDec').css('opacity', num <= 0.801 ? '0.45' : '1');
    $('#dwFontInc').css('opacity', num >= 1.399 ? '0.45' : '1');
    try { localStorage.setItem('bibliolatam_zoom', String(num)); } catch (e) {}
  }

  try {
    var savedZoom = localStorage.getItem('bibliolatam_zoom') || '1';
    applyDwZoom(savedZoom);
  } catch (e) {
    applyDwZoom(1);
  }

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
      try { localStorage.setItem('bibliolatam_theme', 'light'); } catch (e) {}
    } else {
      document.documentElement.setAttribute('data-theme', 'dark');
      try { localStorage.setItem('bibliolatam_theme', 'dark'); } catch (e) {}
    }
  });

  // Top-level workspace router (Omnisearch / Import / APIs / About)
  window.setBibliolatamStep = function(stepKey) {
    $('.dw-topbar .dw-step-btn, .dw-topbar .dw-util-btn[data-step]').removeClass('active');
    $('.dw-topbar [data-step="' + stepKey + '"]').addClass('active');

    if (stepKey === '1' || stepKey === '2' || stepKey === '3' || stepKey === '4') {
      $('.dw-topbar [data-step="1"]').addClass('active');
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

  // Release notes badge & one-time modal prompt per package version
  var $rnBtn = $('#dwReleaseNotesBtn');
  var pkgVer = $rnBtn.length ? ($rnBtn.attr('data-pkg-ver') || '') : '';
  var seenKey = 'bibliolatam_seen_version';

  function markVersionSeen() {
    if (!pkgVer) return;
    try { localStorage.setItem(seenKey, pkgVer); } catch (e) {}
    $rnBtn.removeClass('has-unread');
  }

  function hasUnreadVersion() {
    if (!pkgVer) return false;
    try {
      return localStorage.getItem(seenKey) !== pkgVer;
    } catch (e) {
      return false;
    }
  }

  if (hasUnreadVersion()) {
    $rnBtn.addClass('has-unread');
    $(document).one('shiny:connected', function() {
      setTimeout(function() {
        if (window.Shiny && typeof Shiny.setInputValue === 'function') {
          Shiny.setInputValue('blOpenReleaseNotes', Date.now(), { priority: 'event' });
        }
      }, 350);
    });
  }

  $(document).off('click.dwRnOpen', '#dwReleaseNotesBtn').on('click.dwRnOpen', '#dwReleaseNotesBtn', function() {
    markVersionSeen();
    if (window.Shiny && typeof Shiny.setInputValue === 'function') {
      Shiny.setInputValue('blOpenReleaseNotes', Date.now(), { priority: 'event' });
    }
  });

  $(document).off('click.dwRnAck', '.bl-rn-ack-btn').on('click.dwRnAck', '.bl-rn-ack-btn', function() {
    markVersionSeen();
  });

  $(document).off('hidden.bs.modal.dwRn', '#shiny-modal').on('hidden.bs.modal.dwRn', '#shiny-modal', function() {
    if ($('.bl-rn-modal-body').length || $rnBtn.hasClass('has-unread')) {
      markVersionSeen();
    }
  });

  // Open last-run diagnostic modal from Release Notes or About page
  $(document).off('click.dwOpenDiag', '.bl-open-diag-trigger').on('click.dwOpenDiag', '.bl-open-diag-trigger', function() {
    markVersionSeen();
    var $m = $('#shiny-modal');
    var triggerDiag = function() {
      if (typeof window.setBibliolatamStep === 'function') {
        window.setBibliolatamStep('1');
      }
      setTimeout(function() {
        $('#omniShowDiagBtn').trigger('click');
      }, 120);
    };
    if ($m.length && $m.is(':visible') && typeof $m.modal === 'function') {
      $m.one('hidden.bs.modal', triggerDiag);
      $m.modal('hide');
    } else {
      triggerDiag();
    }
  });
});
