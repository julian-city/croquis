// Dialog to choose which routes of a GTFS to import (mod-load-network.R)

// Show only the routes whose name contains the text
function filterImportRoutes(text) {
  text = text.trim().toLowerCase();
  $('.route-import-list .checkbox').each(function() {
    // Join both names with a space, so that "10 main" finds 10 Main St
    var names = $(this).find('.route-short-name, .route-long-name').map(function() {
      return $(this).text().trim();
    }).get().join(' ').toLowerCase();
    $(this).toggle(names.indexOf(text) !== -1);
  });
}

// Tick or untick the routes that the filter leaves visible
function checkImportRoutes(checked) {
  $('.route-import-list .checkbox:visible input')
    .prop('checked', checked)
    .first()
    .trigger('change'); // Shiny reads the whole group on one change event
}
