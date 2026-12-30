// Copyright (C) 2026 Emacsvox contributors
// SPDX-License-Identifier: GPL-2.0-or-later

import React, {useEffect, useMemo, useRef, useState} from 'react';
import {AccessibilityInfo, AppState, KeyboardAvoidingView, SafeAreaView, ScrollView, StatusBar, StyleSheet, Text, View} from 'react-native';
import {registerRootComponent, requireNativeView, requireOptionalNativeModule} from 'expo';
import {Asset} from 'expo-asset';
import {createAudioPlayer} from 'expo-audio';
import * as Speech from 'expo-speech';
import {WebView} from '@expo/dom-webview';
import {keyboardSource, keyboardTestSource, createKeyboardFocus} from './keyboard';
import {mixerAdapters} from './mixer';
import {createReceiver} from './receiver';
import {Action, colors, Section, Settings, TabBar, TabPage, TerminalReview} from './panels';

const native = requireOptionalNativeModule('IphoneMixer');
const ssh = requireOptionalNativeModule('IphoneTerminal');
const Terminal = ssh ? requireNativeView('IphoneTerminal') : null;
const KeyboardContainer = ssh?.hasShiftReturnShortcut ? requireNativeView('IphoneTerminal', 'PhoneKeyboardContainer') : View;
const sound = require('./assets/open-object.wav');
const chime = require('./assets/visual-line.wav');
const relayPort = process.env.EXPO_PUBLIC_EMACSVOX_PORT || '8787';

const nativeWire = requireOptionalNativeModule('IphoneOmnivox');
const LoudnessSlider = nativeWire?.setSpeechLoudness ? requireNativeView('IphoneOmnivox', 'PhoneSpeechLoudnessView') : null;
const AudioRoutePicker = nativeWire?.hasAudioRoutePicker ? requireNativeView('IphoneOmnivox', 'PhoneAudioRouteView') : null;

function connectionKey(p) {
  return JSON.stringify([p.transport, p.audio, p.worker, p.host, p.port, p.username, p.pin]);
}

function validHost(host) {
  const parts = host.split('.');
  if (parts.length !== 4 || !parts.every(n => /^(0|[1-9]\d{0,2})$/.test(n) && Number(n) <= 255)) return false;
  const [first, second] = parts.map(Number);
  return first === 10 || (first === 172 && second >= 16 && second <= 31) ||
    (first === 192 && second === 168) || (first === 100 && second >= 64 && second <= 127);
}

let audioPreparation;
let nativeChimeReady = false;
function prepareAudio() {
  if (!audioPreparation) {
    audioPreparation = Asset.fromModule(sound).downloadAsync()
      .then(asset => native.prepare(asset.localUri))
      .catch(error => { audioPreparation = undefined; throw error; });
  }
  return audioPreparation;
}

// The receiver must keep its identity when a diagnostic opens or closes.
// Omnivox plays its own cues, so leave the fallback players idle until needed.
function useDirectCue(source, needed) {
  const player = useRef(null);
  useEffect(() => {
    if (needed && !player.current) player.current = createAudioPlayer(source, {downloadFirst: true});
  }, [needed, source]);
  useEffect(() => () => {
    player.current?.release();
    player.current = null;
  }, []);
  return useMemo(() => ({
    get isLoaded() { return player.current?.isLoaded; },
    get currentTime() { return player.current?.currentTime; },
    seekTo: (...args) => player.current.seekTo(...args),
    play: () => player.current.play(),
    pause: () => player.current?.pause(),
  }), []);
}

function App() {
  const [history, setHistory] = useState(() => ssh?.loadConnectionHistory?.() ?? []);
  useEffect(() => { ssh?.saveConnectionHistory?.(history); }, [history]);
  const [settings, setSettings] = useState(() => {
    const profile = ssh?.loadProfile();
    const db = Number(profile?.speechLoudness);
    return {
      host: process.env.EXPO_PUBLIC_EMACSVOX_HOST ?? '', port: '8822', username: '', pin: '',
      transport: ssh ? 'ssh' : 'relay', input: 'field', keepAwake: 'yes', audio: 'direct',
      connectOnOpen: 'no', controlOption: 'voiceover', terminalColumns: '120', commandHyper: 'yes', webBrowser: 'in-app', logSpeech: 'no', ...profile,
      speechLoudness: Number.isInteger(db) && db >= 0 && db <= 6 ? String(db) : '0',
    };
  });
  const active = useRef(false);
  const reconnect = useRef(Boolean(ssh && settings.transport === 'ssh' && settings.connectOnOpen === 'yes'));
  useEffect(() => { nativeWire?.setSpeechLogging?.(settings.logSpeech === 'yes'); }, [settings.logSpeech]);
  useEffect(() => {
    void nativeWire?.setSpeechLoudness?.(Number(settings.speechLoudness));
  }, [settings.speechLoudness]);
  function save(draft) {
    const next = Object.fromEntries(Object.entries(draft).map(([key, value]) => [key, value.trim()]));
    ssh?.saveProfile(next);
    reconnect.current = connectionKey(settings) !== connectionKey(next) && active.current;
    setSettings(next);
  }
  return <Session key={connectionKey(settings)} settings={settings} save={save} active={active} reconnect={reconnect}
    history={history} setHistory={setHistory} />;
}

function EmacsKeyboard({canFocus, controlOption, commandHyper, onKeys, onCheck}) {
  const view = useRef(null);
  const [focusNewInput] = useState(createKeyboardFocus);
  const [loaded, setLoaded] = useState(false);
  const [webGeneration, setWebGeneration] = useState(0);
  const checking = Boolean(onCheck);
  useEffect(() => {
    focusNewInput(loaded && view.current, canFocus && !checking,
      input => input.injectJavaScript("document.getElementById('keys').focus();"));
  }, [loaded, canFocus, checking, focusNewInput]);
  function shortcut(text) {
    if (!canFocus) return;
    if (checking) onCheck('shortcut');
    else onKeys(text);
  }
  const shortcuts = ssh?.hasShiftReturnShortcut ? {
    active: canFocus,
    onShiftReturn: () => shortcut('\x1b[27;2;13~'),
    ...(ssh.hasModifiedLetterShortcuts && {
      onModifiedKey: ({nativeEvent}) => shortcut(nativeEvent.text),
    }),
  } : {};
  return <KeyboardContainer style={styles.keyboard} {...shortcuts}>
    <WebView key={webGeneration} ref={view} source={checking ? keyboardTestSource : keyboardSource}
      style={styles.surface} scrollEnabled={false}
      injectedJavaScriptBeforeContentLoaded={`window.emacsControlOption = ${Boolean(controlOption)}; window.emacsCommandHyper = ${Boolean(commandHyper)};`}
      injectedJavaScript="window.ReactNativeWebView.postMessage('');"
      onMessage={({nativeEvent}) => {
        // Test pages report only stages and have no terminal callback.
        if (nativeEvent.data === '') setLoaded(true);
        else if (checking) onCheck(nativeEvent.data);
        else if (canFocus) onKeys(nativeEvent.data);
      }}
      onContentProcessDidTerminate={() => {
        onCheck?.('restart');
        setLoaded(false);
        setWebGeneration(value => value + 1);
      }} />
  </KeyboardContainer>;
}

function KeyboardTest({foreground, settings}) {
  const [field, setField] = useState('');
  const [result, setResult] = useState('');
  function check(stage) {
    switch (stage) {
      case 'restart': setField(''); setResult(''); break;
      case 'ready': setField('Field not focused.'); break;
      case 'focus': setField('Field focused.'); setResult(''); break;
      case 'blur': setField('Field lost focus.'); break;
      case 'outside': setResult('Key reached the page outside the field.'); break;
      case 'unmapped': setResult('Key reached the field without producing input.'); break;
      case 'input': setResult('Input reached the app.'); break;
      case 'shortcut': setResult('Native shortcut received.'); break;
    }
  }
  useEffect(() => {
    if (result) AccessibilityInfo.announceForAccessibility?.(result);
  }, [result]);
  const status = field ? 'Page ready. ' + field + ' ' + (result || 'No key received.') : 'Waiting for the keyboard page.';
  return <>
    <Text style={styles.status}>Activate Focus Emacs keyboard, then press Return. This test keeps keys on the phone and saves no text.</Text>
    <EmacsKeyboard canFocus={foreground} controlOption={settings.controlOption === 'emacs'}
      commandHyper={settings.commandHyper === 'yes'} onCheck={check} />
    <Text style={styles.status}>{status}</Text>
    <Action title="Read keyboard status" onPress={() => AccessibilityInfo.announceForAccessibility?.(status)} />
  </>;
}

function Session({settings, save, active, reconnect, history, setHistory}) {
  const [tab, setTab] = useState('Terminal');
  const [diagnosticSection, setDiagnosticSection] = useState('');
  const [reviewOpen, setReviewOpen] = useState(false);
  const [browserOpen, setBrowserOpen] = useState(false);
  const browserShowing = useRef(false), browserPreference = useRef(settings.webBrowser);
  browserPreference.current = settings.webBrowser;
  const terminalTab = tab === 'Terminal';
  const [draft, setDraft] = useState(settings);
  const [status, setStatus] = useState('Disconnected');
  const [connection, setConnection] = useState('idle');
  const activeSession = connection !== 'idle';
  const [foreground, setForeground] = useState(AppState.currentState === 'active');
  const [notice, setNotice] = useState(null);
  function connectionStatus(message, announce) {
    setStatus(message);
    if (announce) setNotice({message});
  }
  useEffect(() => {
    if (!notice || !foreground) return;
    // Let VoiceOver finish reading the changed button before giving the result.
    const id = requestAnimationFrame(() => {
      if (AppState.currentState === 'active') {
        AccessibilityInfo.announceForAccessibilityWithOptions(notice.message, {queue: true});
        setNotice(null);
      }
    });
    return () => cancelAnimationFrame(id);
  }, [notice, foreground]);
  const [playback, setPlayback] = useState('');
  const [offer, setOffer] = useState(null);
  const terminalRef = useRef(null);
  const [focusNewTerminal] = useState(createKeyboardFocus);
  const terminalHeading = useRef(null);
  const opened = useRef(false);
  useEffect(() => {
    if (!foreground || !terminalTab || opened.current) return;
    const id = requestAnimationFrame(() => {
      if (!terminalHeading.current) return;
      opened.current = true;
      AccessibilityInfo.sendAccessibilityEvent(terminalHeading.current, 'focus');
    });
    return () => cancelAnimationFrame(id);
  }, [foreground, terminalTab]);
  const [voice, setVoice] = useState('');
  const [keyboard, setKeyboard] = useState(null);
  const [screen, setScreen] = useState('');
  const [timing, setTiming] = useState('');
  const [timingResults, setTimingResults] = useState({});
  const [timingPhase, setTimingPhase] = useState('idle');
  const timingTrial = useRef(null);
  const [trace, setTrace] = useState('');
  useEffect(() => { if (settings.logSpeech !== 'yes' || tab !== 'Diagnostics') setTrace(''); }, [settings.logSpeech, tab]);
  const sshMode = Boolean(ssh) && settings.transport === 'ssh';
  const useWire = sshMode && Boolean(nativeWire) && settings.worker === 'omnivox';
  const mixed = !useWire && Boolean(native) && settings.audio === 'mixed';
  const localTests = foreground && tab === 'Diagnostics' && diagnosticSection === 'Audio tests' && !offer;
  const needCues = !mixed && (localTests || (!useWire && activeSession));
  const directCue = useDirectCue(sound, needCues);
  const directChime = useDirectCue(chime, needCues);
  const adapters = useMemo(() => mixed ? mixerAdapters(native, Speech, setTiming, () => nativeChimeReady)
    : {speech: Speech, cuePlayer: directCue, visualLinePlayer: directChime}, [mixed, directCue, directChime]);
  const [prepared, setPrepared] = useState(!mixed);
  const [prepareAttempt, setPrepareAttempt] = useState(0);
  const [audioFailed, setAudioFailed] = useState(false);
  const host = settings.host;
  const receiver = useMemo(() => createReceiver({
    ...adapters, nativeWire: useWire ? nativeWire : null,
    notificationPlayer: native?.permission && {
      speak: (text, voice, rate) => native.permission(text, voice, rate),
      stop: () => native.stopPermission(),
    },
    tonePlayer: native?.queueTone && {
      prepare: prepareAudio, play: (hz, ms) => native.queueTone(hz, ms), stop: () => native.stopEffects(),
    },
    status: connectionStatus, playback: setPlayback, voiceStatus: setVoice, keyboard: setKeyboard,
    connectionResult: text => {
      const entry = new Date().toLocaleString() + '. ' + text;
      setHistory(previous => [entry, ...previous].slice(0, 6));
    },
    screen: setScreen, sshOffer: value => {
      setOffer(value);
      if (!value) setReviewOpen(false);
    },
    sessionActive: (value, established) => {
      active.current = value;
      setConnection(established ? 'connected' : value ? 'connecting' : 'idle');
      if (!established) setNotice(null);
    },
    openWebLink: ssh?.hasWebBrowser && (async (frame, url) => {
      if (!terminalRef.current || browserShowing.current || AppState.currentState !== 'active') return;
      browserShowing.current = true;
      setBrowserOpen(true);
      try {
        if (!await terminalRef.current.openWebLink(frame, url, browserPreference.current === 'external')) {
          const detail = 'The iPhone could not open the web link.';
          setStatus(detail);
          AccessibilityInfo.announceForAccessibility?.(detail);
        }
      } finally { browserShowing.current = false; setBrowserOpen(false); }
    }),
    openSocket: () => new WebSocket('ws://' + host + (sshMode ? (useWire ? ':8797/speech/ssh/omnivox' : ':8797/speech/ssh') : ':' + relayPort + '/speech')),
  }), [adapters, host, sshMode, useWire, active, setHistory]);
  useEffect(() => {
    if (!mixed) return;
    let live = true;
    prepareAudio().then(async () => {
      if (!live) return;
      setPrepared(true);
      if (native.prepareChime && !nativeChimeReady) {
        try {
          const asset = await Asset.fromModule(chime).downloadAsync();
          await native.prepareChime(asset.localUri);
          nativeChimeReady = true;
        } catch {
          if (live) setPlayback('Visual-line chime unavailable. Emacs will say Visual lines.');
        }
      }
    }, () => {
      if (live) { setAudioFailed(true); connectionStatus('Could not prepare the native mixer.', true); }
    });
    return () => { live = false; };
  }, [mixed, prepareAttempt]);
  useEffect(() => {
    function onState(state) {
      setForeground(state === 'active');
      receiver.appState(state);
    }
    const listener = AppState.addEventListener('change', onState);
    onState(AppState.currentState);
    return () => { listener.remove(); receiver.disconnect(); };
  }, [receiver]);
  useEffect(() => {
    if (reconnect.current && prepared && foreground && terminalTab && !reviewOpen) {
      reconnect.current = false;
      connect();
    }
  }, [receiver, prepared, foreground, terminalTab, reviewOpen]);
  useEffect(() => {
    if (!ssh) return;
    ssh.keepAwake(settings.keepAwake === 'yes' && activeSession);
    return () => { ssh.keepAwake(false); };
  }, [activeSession, settings.keepAwake]);
  function connect() {
    if (!validHost(host) || (sshMode && (!/^\d{1,5}$/.test(settings.port) ||
        Number(settings.port) < 1 || Number(settings.port) > 65535 || !settings.username ||
        !/^ssh-ed25519 [A-Za-z0-9+/=]+(?: .*)?$/.test(settings.pin)))) {
      connectionStatus('Enter the private VPN address and connection details for your Emacs host in Settings, then save.', true);
      setTab('Settings');
      return;
    }
    if (audioFailed) {
      setAudioFailed(false);
      reconnect.current = true;
      setPrepareAttempt(n => n + 1);
    } else if (prepared) {
      receiver.connect();
    }
  }
  const useField = sshMode && offer && settings.input === 'field';
  const keyboardFrame = sshMode && offer && keyboard?.frame === offer.frame ? offer.frame : null;
  const canFocus = foreground && terminalTab && !reviewOpen && !browserOpen;
  function cancelTrial(message) {
    if (timingTrial.current && message) setTiming(message);
    clearTimeout(timingTrial.current?.inputTimer);
    timingTrial.current = null;
    receiver.cancelKeyTiming();
    setTimingPhase('idle');
  }
  useEffect(() => {
    setTimingPhase('idle');
    setTiming('');
    return () => {
      clearTimeout(timingTrial.current?.inputTimer);
      timingTrial.current = null;
      receiver.cancelKeyTiming();
    };
  }, [receiver]);
  useEffect(() => {
    const trial = timingTrial.current;
    if (trial && (!foreground || trial.frame !== keyboardFrame || tab !== 'Diagnostics' || diagnosticSection !== 'Timing tests')) {
      cancelTrial('Timing cancelled.');
    }
  }, [foreground, keyboardFrame, tab, diagnosticSection]);
  function finishTrial(trial, message, measured = false) {
    if (timingTrial.current !== trial) return;
    cancelTrial();
    if (measured) setTimingResults(previous => ({...previous, [trial.local ? 'local' : 'ssh']: message}));
    setTiming(measured ? '' : message);
    AccessibilityInfo.announceForAccessibility?.(message);
  }
  async function armTiming(local) {
    cancelTrial();
    const trial = {local, frame: keyboardFrame};
    timingTrial.current = trial;
    setTimingPhase('preparing');
    setTiming('Preparing the timing test.');
    trial.inputTimer = setTimeout(() => finishTrial(trial, trial.run
      ? 'The test did not receive Return or a button press. Choose a measurement to try again.'
      : 'The phone could not prepare the timing test. Choose a measurement to try again.'), 60000);
    try {
      trial.run = await receiver.prepareKeyTiming(trial.frame, local);
      if (timingTrial.current !== trial) return;
      const prompt = 'To time ' + (local ? 'local speech' : 'speech over SSH') +
        ', press Return in Emacs keyboard or activate Start timing with this button. Escape cancels.';
      setTiming(prompt);
      setTimingPhase('armed');
      AccessibilityInfo.announceForAccessibility?.(prompt);
    } catch (error) { finishTrial(trial, error.message); }
  }
  function timingKey(text) {
    const trial = timingTrial.current;
    if (!trial) return;
    if (text === '\x1b') finishTrial(trial, 'Timing cancelled.');
    else if (text === '\r' || text === '\n' || text === '\r\n') void startTiming('Key');
  }
  async function startTiming(origin) {
    const trial = timingTrial.current;
    if (!trial?.run || trial.waiting) return;
    trial.waiting = true;
    clearTimeout(trial.inputTimer);
    try {
      const measurement = trial.run(async serial => {
        if (!await terminalRef.current?.sendTimingKey(trial.frame, serial)) {
          throw new Error('Could not send the test key.');
        }
      });
      setTimingPhase('measuring');
      setTiming('Waiting for the speech sample.');
      const result = await measurement;
      const route = trial.local ? 'Local speech. ' : 'SSH. ' + origin + ' to returned speech ' + result.returned + ' milliseconds. ';
      const output = result.route ? ' ' + result.route + ' output.' : '';
      const latency = result.outputLatencyMs == null ? '' : ' iOS reports ' + result.outputLatencyMs + ' milliseconds of output latency.';
      finishTrial(trial, route + origin + ' to ' + (result.event === 'buffer' ? 'first scheduled audio' : 'speech start callback') +
        ' ' + result.audio + ' milliseconds.' + output + latency, true);
    } catch (error) { finishTrial(trial, error.message); }
  }
  useEffect(() => {
    focusNewTerminal(terminalTab && !useField && !browserOpen && keyboardFrame, canFocus && terminalRef.current,
      () => terminalRef.current.focusKeyboard());
  }, [useField, keyboardFrame, terminalTab, canFocus, browserOpen, focusNewTerminal]);
  // SwiftTerm closes SSH if its view is detached. Keep it behind the active tab.
  const terminalPage = (
    <ScrollView style={styles.surface} contentContainerStyle={styles.page} keyboardShouldPersistTaps="handled"
      pointerEvents={terminalTab ? 'auto' : 'none'} accessibilityElementsHidden={!terminalTab || reviewOpen}
      importantForAccessibility={terminalTab && !reviewOpen ? 'auto' : 'no-hide-descendants'}>
      <Text ref={terminalHeading} accessible accessibilityRole="header" style={styles.heading}>Terminal</Text>
      <Text accessibilityLabel={'Connection status. ' + status} style={styles.status}>{status}</Text>
      <View style={styles.actions}>
        {connection === 'connecting' ? <Action title="Cancel connection" accessibilityLabel="Connecting. Cancel connection"
            onPress={() => receiver.disconnect('Connection cancelled.', true)} />
          : activeSession ? <Action title="Disconnect" onPress={() => receiver.disconnect('Disconnected', true)} />
          : <Action title="Connect" disabled={!prepared && !audioFailed} onPress={connect} />}
        <Action title="Stop Speech" onPress={() => { cancelTrial(); receiver.stop(); }} />
      </View>
      {sshMode && offer && !useField &&
        <Action title="Focus Emacs terminal" onPress={() => terminalRef.current?.focusKeyboard()} />}
      {terminalTab && !browserOpen && ((useField && keyboardFrame) || keyboard?.sendKeys) &&
        <EmacsKeyboard key={'keyboard-' + (keyboardFrame ?? 'relay') + settings.controlOption + settings.commandHyper} canFocus={canFocus}
          controlOption={settings.controlOption === 'emacs'} commandHyper={Boolean(useField && settings.commandHyper === 'yes')}
          onKeys={text => {
            if (useField) terminalRef.current?.sendKeys(keyboardFrame, text);
            else keyboard?.sendKeys(text);
          }} />}
      {sshMode && offer && <View key={offer.frame} collapsable={false} accessibilityElementsHidden={Boolean(useField)}>
        <Terminal ref={terminalRef} style={styles.nativeTerminal}
          keyboardEnabled={canFocus} commandHyper={settings.commandHyper === 'yes'} minimumColumns={Number(settings.terminalColumns)}
          connection={{host, port:settings.port, username:settings.username, pin:settings.pin,
            frame:offer.frame, client:offer.client, server:offer.server}}
          onSessionStatus={({nativeEvent}) => {
            if (nativeEvent.state === 'connected') receiver.terminalConnected(offer.frame);
            else receiver.terminalClosed(nativeEvent.frame, nativeEvent.detail, nativeEvent.retryable);
          }} /></View>}
      {screen ? <View><Text accessibilityRole="header" style={styles.status}>Terminal screen</Text>
        <Text selectable style={styles.terminal}>{screen}</Text></View> : null}
      {sshMode && offer && <Action title="Review terminal screen" onPress={() => setReviewOpen(true)} />}
    </ScrollView>
  );
  const diagnostics = (
    <TabPage title="Diagnostics">
      <Text accessibilityLabel={'Connection status. ' + status} style={styles.status}>{status}</Text>
      {voice ? <Text style={styles.status}>{voice}</Text> : null}
      {native && <Text style={styles.status}>{useWire ? 'Omnivox on iPhone' : mixed ? 'Native mixer' : 'Direct speech'}</Text>}
      <Action title="Test iPhone Voice" disabled={!prepared} onPress={receiver.testVoice} />
      <Action title="Stop Speech" onPress={() => { cancelTrial('Timing cancelled.'); receiver.stop(); }} />
      {playback ? <Text style={styles.status}>{playback}</Text> : null}
      {sshMode && history.length > 0 && <Section title="Connection history"
        hint="Review the last six connection results saved on this iPhone, most recent first."
        selected={diagnosticSection} select={setDiagnosticSection}>
        {history.map((entry, i) => <Text key={i} style={styles.status}>{entry}</Text>)}
      </Section>}
      <Section title="Keyboard test" hint="Check field focus and key delivery without connecting to Emacs."
        selected={diagnosticSection} select={setDiagnosticSection}>
        <KeyboardTest foreground={foreground} settings={settings} />
      </Section>
      <Section title="Audio tests" hint="Play test tones and earcons on this iPhone."
        selected={diagnosticSection} select={setDiagnosticSection}>
        {native && <Action title="Test half-second tone" onPress={() => receiver.testTone(480)} />}
        {native && <Action title="Test three-second tone" onPress={() => receiver.testTone(3000)} />}
        <Action title="Test Open Object Sound" disabled={!prepared} onPress={receiver.testCue} />
        {adapters.visualLinePlayer && <Action title="Test visual-line chime" disabled={!prepared} onPress={receiver.testVisualLine} />}
        {mixed && <Action title="Test mixed audio" disabled={!prepared} onPress={receiver.testMix} />}
      </Section>
      {useWire && <Section title="Timing tests" hint="Check cue placement and compare SSH and local key latency."
        selected={diagnosticSection} select={setDiagnosticSection}>
        {nativeWire?.armKeyTiming && <>
          {!timingResults.ssh && !timingResults.local && <Text style={styles.status}>No timing measurements yet.</Text>}
          {timingResults.ssh && <Text style={styles.status}>{timingResults.ssh}</Text>}
          {timingResults.local && <Text style={styles.status}>{timingResults.local}</Text>}
          {(timingResults.ssh || timingResults.local) && <Action title="Read timing results aloud"
            disabled={!keyboardFrame || timingPhase !== 'idle'} onPress={() =>
              receiver.readTimingResults([timingResults.ssh, timingResults.local].filter(Boolean).join(' '))} />}
          <Action title="Measure SSH key to speech" disabled={!keyboardFrame} onPress={() => armTiming(false)} />
          <Action title="Measure local key to speech" disabled={!keyboardFrame} onPress={() => armTiming(true)} />
        </>}
        {timing ? <Text style={styles.status}>{timing}</Text> : null}
        {timingPhase === 'armed' && <>
          <Action title="Start timing with this button" onPress={() => { void startTiming('Button'); }} />
          <EmacsKeyboard canFocus={foreground} onKeys={timingKey} />
        </>}
        <Action title="Test timing inside TestCase" disabled={!activeSession} onPress={receiver.testMarkers} />
        {nativeWire?.speechTrace && <Action title="Last reading’s cue timing" disabled={!activeSession} onPress={receiver.lastTiming} />}
      </Section>}
      {nativeWire?.speechTrace && settings.logSpeech === 'yes' && <Section title="Speech trace"
        hint="Read the local recording log or send it to your Emacs host." selected={diagnosticSection} select={setDiagnosticSection}>
        <Action title="Read speech trace" onPress={() => setTrace(nativeWire.speechTrace() || 'The speech trace is empty.')} />
        <Action title="Send speech trace to Emacs host" disabled={!activeSession || !useWire} onPress={receiver.sendSpeechTrace} />
        {trace ? <Text selectable style={styles.terminal}>{trace}</Text> : null}
      </Section>}
    </TabPage>
  );
  return <KeyboardAvoidingView behavior="padding" style={styles.root}>
    <StatusBar barStyle="light-content" />
    <SafeAreaView style={styles.root}>
      <View style={styles.content}>
        {terminalPage}
        {!terminalTab && <View style={styles.tabPage}>
          {tab === 'Diagnostics' ? diagnostics : <Settings draft={draft} ssh={ssh} mixer={native} wire={nativeWire} LoudnessSlider={LoudnessSlider}
            AudioRoutePicker={AudioRoutePicker}
            edit={(k,v) => setDraft(prev => ({...prev, [k]:v}))}
            cancel={() => { setDraft(settings); setTab('Terminal'); }}
            save={() => { save(draft); setTab('Terminal'); }} />}
        </View>}
      </View>
      <TabBar selected={tab} onSelect={next => { if (next !== tab) cancelTrial('Timing cancelled.'); setTab(next); }} />
    </SafeAreaView>
    {reviewOpen && offer && <TerminalReview key={offer.frame} terminalRef={terminalRef} frame={offer.frame}
      close={() => setReviewOpen(false)} />}
  </KeyboardAvoidingView>;
}

const styles = StyleSheet.create({
  root: {flex: 1, backgroundColor: colors.background},
  content: {flex: 1},
  tabPage: {...StyleSheet.absoluteFill, backgroundColor: colors.background},
  surface: {backgroundColor: colors.background},
  page: {flexGrow: 1, gap: 16, backgroundColor: colors.background, paddingHorizontal: 20, paddingVertical: 36},
  heading: {fontSize: 28, fontWeight: '600', color: colors.text},
  status: {fontSize: 20, color: colors.text},
  actions: {flexDirection: 'row', flexWrap: 'wrap', alignItems: 'center', gap: 12},
  nativeTerminal: {height: 360, backgroundColor: colors.background},
  keyboard: {height: 124, alignSelf: 'stretch'},
  terminal: {fontFamily: 'Menlo', fontSize: 14, color: colors.text},
});

registerRootComponent(App);
