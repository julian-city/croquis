// View/center itinerary on map
function viewItinFromList(itinId) {
  Shiny.setInputValue(routesNs + 'itin_list_view_click', {id: itinId, ts: Math.random()}, {priority: 'event'});
}

// Show / hide an itinerary on the map (eye icon on itinerary row)
function toggleItinVisibility(itinId) {
  Shiny.setInputValue(routesNs + 'itin_list_toggle_visibility', {id: itinId, ts: Math.random()}, {priority: 'event'});
}

// Edit itinerary (pencil icon - loads for map editing)
function editItinFromList(itinId) {
  guardItinDraft(function() {
    Shiny.setInputValue(routesNs + 'itin_list_edit_click', {id: itinId, ts: Math.random()}, {priority: 'event'});
  }, itinId);
}

// Delete itinerary (trash icon)
function deleteItinFromList(itinId) {
  if (confirm(jsTr('confirm_delete_itin'))) {
    Shiny.setInputValue(routesNs + 'itin_list_delete_click', {id: itinId, ts: Math.random()}, {priority: 'event'});
  }
}

// Copy/duplicate itinerary
function copyItinFromList(itinId) {
  Shiny.setInputValue(routesNs + 'itin_list_copy_click', {id: itinId, ts: Math.random()}, {priority: 'event'});
}

// Start adding a new itinerary under a route
function startAddingItin(routeId) {
  guardItinDraft(function() {
    Shiny.setInputValue(routesNs + 'itin_list_add_click', {id: routeId, ts: Math.random()}, {priority: 'event'});
  });
}

// Read the inline itinerary form. Returns null if it is not on the page
// (e.g. the route was collapsed while its itinerary was being edited).
function readItinForm() {
  var itinId = document.getElementById('inline_itin_id');
  var directionId = document.getElementById('inline_direction_id');
  var headsign = document.getElementById('inline_trip_headsign');
  if (!itinId || !directionId || !headsign) return null;
  return {
    itin_id: itinId.value,
    direction_id: directionId.value,
    trip_headsign: headsign.value
  };
}

// Save itinerary details from inline form
function saveItinFromForm() {
  var data = readItinForm();
  if (!data) return;
  data.ts = Math.random();
  Shiny.setInputValue(routesNs + 'itin_list_save_data', data, {priority: 'event'});
}

// When direction_id changes in inline form, ask server to recalculate itin_id
function onDirectionChanged() {
  var directionId = document.getElementById('inline_direction_id') ? document.getElementById('inline_direction_id').value : '0';
  Shiny.setInputValue(routesNs + 'inline_direction_changed', {direction_id: directionId, ts: Math.random()}, {priority: 'event'});
}

// Handler for server-driven update of inline_itin_id field
Shiny.addCustomMessageHandler('updateInlineItinId', function(newId) {
  var el = document.getElementById('inline_itin_id');
  if (el) {
    el.value = newId;
  }
});

// Cancel itinerary editing
function cancelItinEdit() {
  Shiny.setInputValue(routesNs + 'itin_list_cancel_click', Math.random(), {priority: 'event'});
}

// == Unsaved changes guard ============================================
//
// Actions that would leave or erase the itinerary being edited go through
// guardItinDraft(). The server checks for unsaved changes, shows the
// Save / Discard / Keep editing dialog if there are any, and sends
// 'resumeItinAction' once the action can go ahead.

var pendingItinAction = null;
var bypassItinTabGuard = false;

// itinId: itinerary the action targets, if any
function guardItinDraft(action, itinId) {
  if (!window.croquis_editing_mode) {
    action();
    return;
  }
  pendingItinAction = action;
  Shiny.setInputValue(
    routesNs + 'itin_leave_request',
    {form: readItinForm(), itin_id: itinId || null, ts: Math.random()},
    {priority: 'event'}
  );
}

Shiny.addCustomMessageHandler('resumeItinAction', function(_) {
  var action = pendingItinAction;
  pendingItinAction = null;
  if (action) action();
});

// Hold tab changes away from the routes module while editing
$(document).on('show.bs.tab', 'a[data-toggle="tab"]', function(e) {
  if (bypassItinTabGuard || !window.croquis_editing_mode) return;
  if ($(e.relatedTarget).attr('data-value') !== 'routes') return;

  e.preventDefault();
  var link = e.target;
  guardItinDraft(function() {
    bypassItinTabGuard = true;
    $(link).tab('show');
    bypassItinTabGuard = false;
  });
});
