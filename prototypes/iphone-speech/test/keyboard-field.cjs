// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later

const assert = require('node:assert/strict');
const vm = require('node:vm');
const { keyboardSource } = require('../keyboard');

// Run the document shipped to the WebView, with its normal postMessage boundary.
function keyboardField(postMessage, controlOption = false, commandHyper = false) {
  const listeners = {};
  const field = {value: '', addEventListener(name, fn) { listeners[name] = fn; }};
  const html = decodeURIComponent(keyboardSource.uri.split(',')[1]);
  // The bundled page contains exactly one inline script.
  const page = html.split('<script>');
  assert.equal(page.length, 2, 'Expected one keyboard script');
  const parts = page[1].split('</script>');
  assert.equal(parts.length, 2, 'Expected the end of the keyboard script');
  vm.runInNewContext(parts[0], {
    document: {getElementById: () => field},
    window: {ReactNativeWebView: {postMessage}, emacsControlOption: controlOption, emacsCommandHyper: commandHyper},
  });
  function down(key, modifiers) {
    let prevented = false;
    listeners.keydown({key, ...modifiers, preventDefault() { prevented = true; }});
    return prevented;
  }
  return {field, listeners, down};
}
module.exports = { keyboardField };
