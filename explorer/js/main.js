/* Starts the explorer once the data, core, components and views are loaded. */
(function () {
  'use strict';
  if (!window.EXPLORER_DATA || !window.EX) {
    document.getElementById('ex-main').textContent = 'The data file data/explorer.js could not be loaded.';
    return;
  }
  window.EX.start();
})();
