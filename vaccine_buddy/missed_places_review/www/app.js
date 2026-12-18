// Missed places review -- browser side.

// The reviewer's name, kept in this browser (sent to the server on connect;
// '' if none saved, or storage is blocked).
$(document).on('shiny:connected', function() {
  var n = '';
  try { n = window.localStorage.getItem('mp_user') || ''; } catch (e) {}
  Shiny.setInputValue('stored_name', n, {priority: 'event'});
});
Shiny.addCustomMessageHandler('store_name', function(m) {
  try { window.localStorage.setItem('mp_user', m.name); } catch (e) {}
});
