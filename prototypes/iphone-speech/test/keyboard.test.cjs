// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later

const test = require('node:test');
const assert = require('node:assert/strict');
const { keyboardField } = require('./keyboard-field.cjs');
const { createKeyboardFocus, keyboardTestSource } = require('../keyboard');
const { createReceiver } = require('../receiver');

test('the focus button returns input to the field without sending a key', () => {
  const sent = [];
  const {field, document, focus, down} = keyboardField(text => sent.push(text));
  focus();
  assert.equal(document.activeElement, field);
  field.blur();
  focus();
  focus();
  assert.equal(document.activeElement, field);
  assert.deepEqual(sent, []);
  assert.ok(down('n', {ctrlKey: true}));
  assert.deepEqual(sent, ['\x0e']);
});

test('the local keyboard check reports stages without exposing key values or pastes', () => {
  const events = [];
  const {field, listeners, pageEvents, focus, down} = keyboardField(event => events.push(event), false, true, keyboardTestSource);
  assert.deepEqual(events, ['ready']);
  pageEvents.keydown({target: null});
  focus();
  assert.ok(down('Enter'));
  assert.ok(down('n', {ctrlKey: true}));
  assert.ok(!down('f', {ctrlKey: true, altKey: true}));
  field.value = 'private text';
  listeners.input({});
  assert.equal(field.value, '');
  field.blur();
  assert.deepEqual(events, ['ready', 'outside', 'focus', 'input', 'input', 'unmapped', 'input', 'blur']);
});

test('keyboard field forwards Emacs sequences and committed Unicode text', () => {
  const sent = [];
  const {field, listeners, down} = keyboardField(text => sent.push(text));
  for (const key of ['n', 'x', 'f', 's', 'g']) assert.ok(down(key, {ctrlKey: true}));
  assert.ok(down('Escape'));
  assert.ok(!down('x'));
  field.value = 'x';
  listeners.input({});
  assert.ok(!down('n', {ctrlKey: true, altKey: true}));
  assert.ok(!down('c', {metaKey: true}));
  assert.deepEqual(sent, ['\x0e', '\x18', '\x06', '\x13', '\x07', '\x1b', 'x']);
  sent.length = 0;
  field.value = 'é'.repeat(255) + '🌱';
  listeners.input({isComposing: true});
  assert.equal(sent.length, 0);
  listeners.compositionend();
  listeners.input({});
  assert.deepEqual(sent, ['é'.repeat(255), '🌱']);
  assert.equal(field.value, '');
});

test('Option letters send Meta once and leave VoiceOver chords to iOS', () => {
  const sent = [];
  const {down} = keyboardField(text => sent.push(text));
  assert.ok(down('x', {altKey: true}));
  assert.ok(down('≈', {altKey: true, code: 'KeyX'}));
  assert.ok(down('ƒ', {altKey: true, code: 'KeyF'}));
  assert.ok(down('Dead', {altKey: true, shiftKey: true, code: 'KeyE'}));
  assert.ok(down('a', {altKey: true, code: 'KeyQ'}));
  assert.ok(!down('ƒ', {altKey: true, ctrlKey: true, code: 'KeyF'}));
  assert.ok(!down('ƒ', {altKey: true, metaKey: true, code: 'KeyF'}));
  assert.ok(!down('Dead', {altKey: true, isComposing: true, code: 'KeyE'}));
  assert.ok(!down('Alt', {altKey: true, code: 'AltLeft'}));
  assert.deepEqual(sent, ['\x1bx', '\x1bx', '\x1bf', '\x1bE', '\x1ba']);
});

test('Command chords encode Hyper while composition, VoiceOver and a disabled mapping stay local', () => {
  const sent = [];
  const {down} = keyboardField(text => sent.push(text), false, true);
  assert.equal(down('Meta', {metaKey: true, code: 'MetaLeft'}), false);
  assert.ok(down('x', {metaKey: true, code: 'KeyX'}));
  assert.ok(down('F', {metaKey: true, ctrlKey: true, shiftKey: true, code: 'KeyF'}));
  assert.ok(down('>', {metaKey: true, shiftKey: true, code: 'Period'}));
  assert.ok(down('ArrowLeft', {metaKey: true}));
  assert.ok(down('F5', {metaKey: true}));
  assert.equal(down('x', {metaKey: true, altKey: true, ctrlKey: true, code: 'KeyX'}), false);
  assert.equal(down('x', {metaKey: true, code: 'KeyX', isComposing: true}), false);
  assert.deepEqual(sent, ['\x1b[120;17u','\x1b[102;22u','\x1b[62;17u','\x1b[1;17D','\x1b[15;17~']);
});

test('hardware j and Shift+j bypass text editing, while composition and paste use the field', () => {
  const sent = [];
  const {field, listeners, down} = keyboardField(text => sent.push(text));
  assert.ok(down('j', {code: 'KeyJ'}));
  assert.ok(down('J', {code: 'KeyJ', shiftKey: true}));
  assert.ok(down('a', {code: 'KeyQ'}));
  assert.ok(!down('j', {code: 'KeyJ', isComposing: true}));
  assert.ok(!down('j', {code: 'KeyJ', keyCode: 229}));
  assert.ok(!down('j', {code: 'KeyJ', cancelable: false}));
  assert.ok(!down('j', {code: 'KeyJ', getModifierState: key => key === 'AltGraph'}));
  assert.ok(!down('Process', {code: 'KeyJ'}));
  assert.ok(!down('j'));
  assert.ok(!down('j', {code: 'Unidentified'}));
  field.value = '日本';
  listeners.compositionend();
  listeners.input({});
  field.value = 'pasted';
  listeners.input({});
  assert.deepEqual(sent, ['j', 'J', 'a', '日本', 'pasted']);
});

test('Option punctuation sends one Emacs Meta chord and ordinary accents remain text', () => {
  const sent = [];
  const {field, listeners, down} = keyboardField(text => sent.push(text));
  const meta = {altKey: true, shiftKey: true};
  assert.ok(down('˘', {...meta, code: 'Period'}));
  assert.ok(down('¯', {...meta, code: 'Comma'}));
  assert.ok(down('Dead', {...meta, code: 'Period'}));
  assert.ok(down('˘', {...meta, code: 'Unidentified'}));
  assert.ok(down('¯', {...meta, getModifierState: key => key === 'AltGraph'}));
  assert.ok(down('<', {altKey: true, code: 'IntlBackslash'}));
  assert.ok(down('>', {...meta, code: 'IntlBackslash'}));
  assert.ok(!down('˘', {...meta, ctrlKey: true, code: 'Period'}));
  assert.ok(!down('¯', {...meta, metaKey: true, code: 'Comma'}));
  assert.ok(!down('Dead', {...meta, isComposing: true, code: 'Comma'}));
  assert.ok(down('>', {shiftKey: true, code: 'Period'}));
  field.value = '¯˘';
  listeners.input({});
  assert.deepEqual(sent, ['\x1b>', '\x1b<', '\x1b>', '\x1b>', '\x1b<', '\x1b<', '\x1b>', '>', '¯˘']);
});

test('Meta colon keeps Shift and shifted Control letters remain distinct from ordinary Control bytes', () => {
  const sent = [];
  const {down} = keyboardField(bytes => sent.push(bytes), true);
  assert.ok(down(';', {code: 'Semicolon', altKey: true}));
  assert.ok(down(';', {code: 'Semicolon', altKey: true, shiftKey: true}));
  assert.ok(down('Ú', {code: 'Semicolon', altKey: true, getModifierState: key => key === 'Shift'}));
  assert.deepEqual(sent.splice(0), ['\x1b;', '\x1b:', '\x1b:']);
  for (const letter of 'abcdefghijklmnopqrstuvwxyz') {
    const code = 'Key' + letter.toUpperCase();
    const byte = String.fromCharCode(letter.charCodeAt(0) & 31);
    assert.ok(down(byte, {code, ctrlKey: true}));
    assert.ok(down(byte, {code, ctrlKey: true, shiftKey: true}));
    assert.ok(down(letter.toUpperCase(), {code, ctrlKey: true, altKey: true, shiftKey: true}));
    assert.deepEqual(sent.splice(0), [byte, '\x1b[' + letter.charCodeAt(0) + ';6u', '\x1b[' + letter.charCodeAt(0) + ';8u']);
  }
});

test('shifted Meta punctuation, physical function keys and editing keys keep their modifiers', () => {
  const sent = [];
  const {down} = keyboardField(bytes => sent.push(bytes), true);
  function check(key, modifiers, bytes) {
    assert.ok(down(key, modifiers), key);
    assert.equal(sent.pop(), bytes, key);
  }
  const pairs = {Comma:',<', Period:'.>', Slash:'/?', Semicolon:';:', Quote:"'\"",
    BracketLeft:'[{', BracketRight:']}', Backslash:'\\|', Minus:'-_', Equal:'=+', Backquote:'\x60~'};
  for (const [code, [plain, shifted]] of Object.entries(pairs)) {
    check(plain, {code, altKey:true}, '\x1b' + plain);
    check(plain, {code, altKey:true, shiftKey:true}, '\x1b' + shifted);
  }
  for (const [number, char] of Array.from(')!@#$%^&*(').entries()) {
    check('Dead', {code:'Digit' + number, altKey:true, shiftKey:true}, '\x1b' + char);
  }
  for (const [key, suffix] of Object.entries({ArrowUp:'A', ArrowDown:'B', ArrowLeft:'D',
    ArrowRight:'C', Home:'H', End:'F', F1:'P', F2:'Q', F3:'R', F4:'S'})) {
    check(key, {ctrlKey:true, shiftKey:true}, '\x1b[1;6' + suffix);
  }
  for (const [key, code] of Object.entries({Insert:2, Delete:3, PageUp:5, PageDown:6,
    F5:15, F6:17, F7:18, F8:19, F9:20, F10:21, F11:23, F12:24})) {
    check(key, {ctrlKey:true, shiftKey:true}, '\x1b[' + code + ';6~');
  }
  for (const [key, code] of [['Escape',27], ['Backspace',127]]) {
    check(key, {}, String.fromCharCode(code));
    check(key, {shiftKey:true}, '\x1b[' + code + ';2u');
    check(key, {ctrlKey:true}, '\x1b[' + code + ';5u');
    check(key, {ctrlKey:true, shiftKey:true}, '\x1b[' + code + ';6u');
  }
});

test('old keyboard events cannot enter a replacement session', () => {
  const sent = [];
  let field, socket;
  const receiver = createReceiver({
    speech: {stop: async () => true}, status() {}, keyboard: value => { field = value; },
    openSocket: () => (socket = {readyState: 1, send: text => sent.push(text), close() {}}),
  });
  const ready = (keyboard, id = 0) => socket.onmessage({data: JSON.stringify({type:'ready', id, keyboard})});
  try {
    receiver.connect();
    ready(true);
    const old = field;
    old.sendKeys('a');
    receiver.connect();
    ready(false);
    assert.equal(field, null);
    old.sendKeys('stale');
    receiver.connect();
    receiver.stop();
    ready(true, 1);
    old.sendKeys('stale');
    field.sendKeys('b');
    assert.deepEqual(sent, ['key a', 'reset 1', 'key b']);
  } finally { receiver.disconnect(); }
});

test('terminal modifiers, function keys and Control+Meta with either VoiceOver modifier', () => {
  const bytes = [];
  const field = keyboardField(key => bytes.push(key));
  const meta = {altKey: true};
  const ctrl = {ctrlKey: true};
  const both = {...ctrl, ...meta};
  for (const [key, modifiers, expected] of [
    [' ', ctrl, '\x00'], ['6', ctrl, '\x1e'], ['_', ctrl, '\x1f'], ['/', ctrl, '\x1b[27;5;47~'],
    ['ﬁ', {...meta, code: 'Digit5', shiftKey: true}, '\x1b%'],
    ['…', {...meta, code: 'Semicolon'}, '\x1b;'], ['Dead', {...meta, code: 'KeyU'}, '\x1bu'],
    ['Backspace', meta, '\x1b\x7f'], ['ArrowRight', ctrl, '\x1b[1;5C'],
    ['ArrowLeft', meta, '\x1b[1;3D'], ['PageDown', {shiftKey: true}, '\x1b[6;2~'],
    ['Tab', {shiftKey: true}, '\x1b[Z'], ['Tab', ctrl, '\x1b[27;5;9~'],
    ['Enter', {code: 'Enter', shiftKey: true}, '\x1b[27;2;13~'],
    ['Unidentified', {code: 'Enter', shiftKey: true}, '\x1b[27;2;13~'],
    ['Return', {code: 'NumpadEnter', shiftKey: true}, '\x1b[27;2;13~'],
    ['Enter', {code: 'Enter', getModifierState: key => key === 'Shift'}, '\x1b[27;2;13~'],
    ['Enter', {code: 'Enter'}, '\r'],
    ['j', {...ctrl, code: 'KeyJ'}, '\n'], ['\n', {...ctrl, code: 'KeyJ'}, '\n'],
    ['n', {...ctrl, cancelable: false}, '\x0e'], ['Escape', {cancelable: false}, '\x1b'],
    ['F1', {}, '\x1bOP'], ['F4', ctrl, '\x1b[1;5S'], ['F12', {}, '\x1b[24~'],
  ]) {
    assert.ok(field.down(key, modifiers), key);
    assert.equal(bytes.pop(), expected, key);
  }
  assert.ok(!field.down('f', both));
  assert.ok(field.down('Escape'));
  assert.ok(field.down('f', ctrl));
  assert.equal(bytes.join(''), '\x1b\x06');
  bytes.length = 0;
  const unlocked = keyboardField(key => bytes.push(key), true);
  assert.ok(unlocked.down('ƒ', {...both, code: 'KeyF'}));
  assert.ok(unlocked.down('ArrowLeft', both));
  assert.ok(!unlocked.down('f', {...both, metaKey: true}));
  assert.ok(!unlocked.down('@', {...both, getModifierState: key => key === 'AltGraph'}));
  assert.deepEqual(bytes, ['\x1b\x06', '\x1b[1;7D']);
});

test('SSH keyboard becomes available once both the terminal and speech frame are ready', () => {
  const events = [];
  let socket;
  const receiver = createReceiver({
    speech: {stop: async () => true}, status() {}, keyboard: value => events.push(value?.frame ?? null),
    openSocket: () => (socket = {readyState: 1, close() {}, send() {}}),
  });
  const packet = value => socket.onmessage({data: JSON.stringify(value)});
  const offer = frame => packet({type:'ssh', frame, client:'client', server:'server'});
  const ready = (id = 0) => packet({type:'ready', id});
  try {
    receiver.connect();
    offer('first');
    ready();
    assert.deepEqual(events, [null]);
    receiver.terminalConnected('first');
    receiver.stop();
    ready(1);
    assert.deepEqual(events, [null, 'first']);
    receiver.disconnect();
    receiver.connect();
    offer('second');
    receiver.terminalConnected('first');
    receiver.terminalConnected('second');
    assert.equal(events.at(-1), null);
    ready();
    assert.equal(events.at(-1), 'second');
    receiver.disconnect();
    receiver.terminalConnected('second');
    assert.equal(events.at(-1), null);
  } finally { receiver.disconnect(); }
});

test('keyboard focus waits for a visible ready input and stays put after Stop or Settings', () => {
  const focus = createKeyboardFocus(), requests = [];
  const request = target => requests.push(target);
  focus(null, true, request);
  focus('first', false, request);
  assert.deepEqual(requests, []);
  focus('first', true, request);
  focus('first', true, request);
  focus('first', false, request);
  focus('first', true, request);
  assert.deepEqual(requests, ['first']);
  focus(null, false, request);
  focus('second', false, request);
  focus('second', true, request);
  assert.deepEqual(requests, ['first', 'second']);
});
