#' Internal Lucide SVG Icon Library (ISC License)
#'
#' Generates crisp, uniform outline SVG icons (1.6px stroke, round caps/joins)
#' modeled after Lucide / SF Symbols with zero external CDN requests and pure
#' 7-bit ASCII paths.
#'
#' @param name Character scalar icon name.
#' @param size Numeric pixel size (width and height). Default `14`.
#' @param class Optional extra CSS class(es).
#' @return Character scalar containing raw `<svg>...</svg>` markup.
#' @noRd
bl_icon_svg <- function(name, size = 14, class = "") {
  paths <- switch(
    as.character(name),
    "search" = '<circle cx="11" cy="11" r="8"/><path d="m21 21-4.3-4.3"/>',
    "sliders" = '<line x1="21" x2="14" y1="4" y2="4"/><line x1="10" x2="3" y1="4" y2="4"/><line x1="21" x2="12" y1="12" y2="12"/><line x1="8" x2="3" y1="12" y2="12"/><line x1="21" x2="16" y1="20" y2="20"/><line x1="12" x2="3" y1="20" y2="20"/><line x1="14" x2="14" y1="2" y2="6"/><line x1="8" x2="8" y1="10" y2="14"/><line x1="16" x2="16" y1="18" y2="22"/>',
    "panel-left" = '<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M9 3v18"/>',
    "panel-left-close" = '<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M9 3v18"/><path d="m16 15-3-3 3-3"/>',
    "panel-right" = '<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M15 3v18"/>',
    "panel-right-close" = '<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M15 3v18"/><path d="m8 9 3 3-3 3"/>',
    "maximize" = '<polyline points="15 3 21 3 21 9"/><polyline points="9 21 3 21 3 15"/><line x1="21" x2="14" y1="3" y2="10"/><line x1="3" x2="10" y1="21" y2="14"/>',
    "bar-chart" = '<line x1="12" x2="12" y1="20" y2="10"/><line x1="18" x2="18" y1="20" y2="4"/><line x1="6" x2="6" y1="20" y2="16"/>',
    "code" = '<polyline points="16 18 22 12 16 6"/><polyline points="8 6 2 12 8 18"/>',
    "copy" = '<rect width="14" height="14" x="8" y="8" rx="2" ry="2"/><path d="M4 16c-1.1 0-2-.9-2-2V4c0-1.1.9-2 2-2h10c1.1 0 2 .9 2 2"/>',
    "history" = '<path d="M3 12a9 9 0 1 0 9-9 9.75 9.75 0 0 0-6.74 2.74L3 8"/><path d="M3 3v5h5"/><path d="M12 7v5l4 2"/>',
    "settings" = '<path d="M12.22 2h-.44a2 2 0 0 0-2 2v.18a2 2 0 0 1-1 1.73l-.43.25a2 2 0 0 1-2 0l-.15-.08a2 2 0 0 0-2.73.73l-.22.38a2 2 0 0 0 .73 2.73l.15.1a2 2 0 0 1 1 1.72v.51a2 2 0 0 1-1 1.74l-.15.09a2 2 0 0 0-.73 2.73l.22.38a2 2 0 0 0 2.73.73l.15-.08a2 2 0 0 1 2 0l.43.25a2 2 0 0 1 1 1.73V20a2 2 0 0 0 2 2h.44a2 2 0 0 0 2-2v-.18a2 2 0 0 1 1-1.73l.43-.25a2 2 0 0 1 2 0l.15.08a2 2 0 0 0 2.73-.73l.22-.39a2 2 0 0 0-.73-2.73l-.15-.08a2 2 0 0 1-1-1.74v-.5a2 2 0 0 1 1-1.74l.15-.09a2 2 0 0 0 .73-2.73l-.22-.38a2 2 0 0 0-2.73-.73l-.15.08a2 2 0 0 1-2 0l-.43-.25a2 2 0 0 1-1-1.73V4a2 2 0 0 0-2-2z"/><circle cx="12" cy="12" r="3"/>',
    "check" = '<path d="M20 6 9 17l-5-5"/>',
    "check-circle" = '<path d="M22 11.08V12a10 10 0 1 1-5.93-9.14"/><path d="m9 11 3 3L22 4"/>',
    "minus" = '<path d="M5 12h14"/>',
    "plus" = '<path d="M5 12h14"/><path d="M12 5v14"/>',
    "globe" = '<circle cx="12" cy="12" r="10"/><path d="M12 2a14.5 14.5 0 0 0 0 20 14.5 14.5 0 0 0 0-20"/><path d="M2 12h20"/>',
    "trash" = '<path d="M3 6h18"/><path d="M19 6v14c0 1-1 2-2 2H7c-1 0-2-1-2-2V6"/><path d="M8 6V4c0-1 1-2 2-2h4c1 0 2 1 2 2v2"/><line x1="10" x2="10" y1="11" y2="17"/><line x1="14" x2="14" y1="11" y2="17"/>',
    "rotate-ccw" = '<path d="M3 12a9 9 0 1 0 9-9 9.75 9.75 0 0 0-6.74 2.74L3 8"/><path d="M3 3v5h5"/>',
    "chevron-left" = '<path d="m15 18-6-6 6-6"/>',
    "chevron-right" = '<path d="m9 18 6-6-6-6"/>',
    "chevron-down" = '<path d="m6 9 6 6 6-6"/>',
    "x" = '<path d="M18 6 6 18"/><path d="m6 6 12 12"/>',
    "download" = '<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" x2="12" y1="15" y2="3"/>',
    "upload" = '<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="17 8 12 3 7 8"/><line x1="12" x2="12" y1="3" y2="15"/>',
    "file-text" = '<path d="M15 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V7Z"/><path d="M14 2v4a2 2 0 0 0 2 2h4"/><path d="M10 9H8"/><path d="M16 13H8"/><path d="M16 17H8"/>',
    "terminal" = '<polyline points="4 17 10 11 4 5"/><line x1="12" x2="20" y1="19" y2="19"/>',
    "layers" = '<path d="m12.83 2.18a2 2 0 0 0-1.66 0L2.6 6.08a1 1 0 0 0 0 1.83l8.58 3.91a2 2 0 0 0 1.66 0l8.58-3.9a1 1 0 0 0 0-1.83Z"/><path d="m22 17.65-9.17 4.16a2 2 0 0 1-1.66 0L2 17.65"/><path d="m22 12.65-9.17 4.16a2 2 0 0 1-1.66 0L2 12.65"/>',
    "info" = '<circle cx="12" cy="12" r="10"/><path d="M12 16v-4"/><path d="M12 8h.01"/>',
    "help-circle" = '<circle cx="12" cy="12" r="10"/><path d="M9.09 9a3 3 0 0 1 5.83 1c0 2-3 3-3 3"/><path d="M12 17h.01"/>',
    "external-link" = '<path d="M15 3h6v6"/><path d="M10 14 21 3"/><path d="M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6"/>',
    "mail" = '<rect width="20" height="16" x="2" y="4" rx="2"/><path d="m22 7-8.97 5.7a1.94 1.94 0 0 1-2.06 0L2 7"/>',
    "status-inc" = '<circle cx="12" cy="12" r="10" fill="var(--bl-success)" stroke="none"/><path d="m8.2 12.2 2.5 2.5 5.2-5.4" stroke="#ffffff" stroke-width="2.2"/>',
    "status-may" = '<circle cx="12" cy="12" r="10" fill="var(--bl-warn)" stroke="none"/><path d="M9 15 15 9" stroke="#ffffff" stroke-width="2.2"/>',
    "status-exc" = '<circle cx="12" cy="12" r="10" fill="var(--bl-danger)" stroke="none"/><path d="m9 9 6 6m0-6-6 6" stroke="#ffffff" stroke-width="2.2"/>',
    "status-missing" = '<circle cx="12" cy="12" r="10" fill="var(--text-faint)" fill-opacity="0.45" stroke="none"/><path d="m9 9 6 6m0-6-6 6" stroke="#ffffff" stroke-width="2.1"/>',
    '<circle cx="12" cy="12" r="9"/>'
  )

  cls <- trimws(paste("bl-ico", class))
  sprintf(
    '<svg class="%s" width="%s" height="%s" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.65" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>',
    cls, as.character(size), as.character(size), paths
  )
}

#' Render a Lucide SVG Icon as Shiny HTML
#'
#' @param name Character scalar icon name (see `bl_icon_svg()`).
#' @param size Numeric pixel size. Default `14`.
#' @param class Optional CSS class string.
#' @return A `shiny::HTML` object.
#' @noRd
bl_icon <- function(name, size = 14, class = "") {
  shiny::HTML(bl_icon_svg(name = name, size = size, class = class))
}
