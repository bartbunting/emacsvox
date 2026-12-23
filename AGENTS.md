# Emacsvox repository workflow

## Working with the maintainer

- Inspect the relevant code, local configuration, and `git status --short`
  before editing. Explain the intended change briefly, then carry the requested
  work through implementation and verification. Resolve routine implementation
  choices from the repository and conversation instead of requesting approval
  at each step.
- Keep the active task and accepted constraints across follow-up messages.
  Answer status questions briefly and continue the work; treat corrections as
  steering unless the maintainer cancels or replaces the task.
- Ask before broad refactors, dependency changes, destructive actions, public
  API changes, file moves, or compatibility-layer removals when that scope has
  not already been authorized. Complete independent, authorized preparation
  while waiting. Release publication has its own fresh-approval rule below.
- Apply instructions to the task they govern. Historical design handoffs are
  not global requirements to stop or change models. If an applicable rule
  prevents progress, name its file and exact requirement and explain what is
  still needed; distinguish the rule from your interpretation.
- Keep updates and final responses concise and easy to follow through speech.
  Lead with the result, use plain language, and summarize changes, checks, and
  remaining uncertainty. Avoid long log dumps, repeated plans, and elaborate
  formatting for routine work.
- Use `rg` and bounded reads. Parallelize independent inspections; serialize
  edits, compilation, generated-file updates, and checks that consume their
  results. Do not silently fix unrelated findings.
- Update [docs/ui-settings-plan.org](docs/ui-settings-plan.org) only when work
  changes an active UI milestone, unresolved design decision, settings coverage
  gap, or outstanding acceptance task. Keep entries concise and link to existing
  issues or design documents. Do not duplicate routine bug-fix history, test
  logs, commits, or live-session reload details. Remove completed items once
  their durable outcome is recorded elsewhere; Git retains the history.

## Writing style

- Use standard Emacsvox feedback for equivalent actions in every integration.
  Reuse the character reader, configured line and edit cues, and typing echo
  preferences. Add spoken context when it helps identify the result.
- Keep spoken menu feedback concise. Announce menu and section titles on
  entry or when crossing sections, rather than repeating them before each
  item. Speak the key itself without a "shortcut" label. Repeated adjustments
  should announce the new value promptly and interrupt obsolete main speech.
- Give every settings-menu item and choice a useful explanation of its effect.
  State scope and important dependencies or exceptions. Keep arrow feedback
  concise, and provide fuller Help where needed; repeating the label or saying
  "Change this setting" is not an explanation. Prefer browsable lists for
  multi-option choices, showing the current value without applying on navigation.
- Apply these rules to documentation, including ADRs and reports, code comments,
  commit messages, and PR descriptions. Use concise, plain language that reads
  naturally through speech. State the behaviour, decision, and reason directly.
- Address readers as "you" in instructions. Use "the user" when describing
  interaction with the software. Do not use "the maintainer" as a stand-in for
  someone using the application.
- Record decisions independently of the conversation that produced them.
  Prefer "Accepted on DATE" or "The policy was revised on DATE" to "the
  maintainer requested/approved/selected". Explain the rationale and resulting
  behaviour without narrating requests or personal preferences.
- Name people or project roles when attribution or responsibility matters,
  such as authorship, copyright, or release approval authority. Preserve source
  header metadata and required historical attribution.
- Before finishing, review added and changed prose for unnecessary references
  to who requested a change and replace them with the decision or behaviour.

## Reasoning effort

- Treat effort levels as recommendations suited to the remaining work. High is
  the normal choice for substantive implementation, debugging, and review;
  Low or Medium suits mechanical edits, straightforward documentation, and
  routine Git operations.
- Recommend Xhigh (XHI) for unresolved architecture, interactions between Emacs
  and Omnivox, concurrency problems, or difficult failures with competing
  explanations. Reserve Max for exceptional cases where Xhigh leaves a
  specific, consequential question unresolved. Give the question and evidence
  already gathered; task length alone does not justify higher effort. Missing
  logs or a reproduction usually call for investigation first.
- Reassess effort when an investigation or design decision settles and before
  continuing implementation. When ongoing Xhigh or Max work no longer needs
  that level, proactively recommend dropping to High, or Low or Medium for
  routine remaining work, to conserve tokens and time. Do not retain elevated
  effort merely because an earlier phase needed it.
- Recommend a warranted change in one concise update naming the proposed level
  and why it suits the remaining work. Avoid repeated suggestions or pauses for
  minor adjustments. Continue authorized work at the current level unless the
  maintainer requested an explicit handoff stop; honour those stops only for
  the task they govern.
- These instructions guide recommendations; they do not change the session's
  configured effort. Leave the actual setting to the maintainer or an explicitly
  authorized session control, and never claim a switch occurred without
  confirmation from that control.

## Repository invariants

- Before changing architecture, workflows, versioning, release tooling, or
  documentation publication, read every architecture decision record under
  `docs/adr/` and follow all accepted decisions. Do not rely on a single ADR in
  isolation; later records may refine earlier decisions.
- Preserve named authors and copyright holders when editing source headers;
  follow the attribution and licensing policy in `docs/adr/`. Run
  `make headers-check` after changing a maintained Lisp header, attribution,
  licence notice, or package metadata. Do not apply the default project licence
  to a file listed as an exception in `THIRD_PARTY_NOTICES`.
- Preserve existing tracked and untracked work. Never clean, reset, stash, or
  discard a dirty worktree merely to satisfy a build precondition.

## Repository privacy check

Stage the files you intend to share and run `make privacy-check` to reproduce
the GitHub Actions check locally. It scans the Git index, including files
excluded from release archives. It checks text and supported compressed
archives for named home directories, private VPN hostnames, private-key
headers, signed tokens and radio listener tokens. Under `docs/evidence/` it
also flags raw session event logs and snapshots by filename. Findings identify
the file, line where available, and rule. Replace personal paths with repository-relative paths or
environment variables, and use synthetic data in fixtures. Keep raw speech
captures in private local storage.

Run `make privacy-test` when changing the rules. Historical and fixture path
exceptions identify reviewed lines in individual files. The check covers the
staged snapshot. Earlier commits and spoken content in media need separate
review.

## Lisp builds and verification

- Establish how the current change will be tried: a fresh normal Emacsvox
  profile, a fresh test Emacs explicitly loading source, or a supported narrow
  reload in an existing session. Use the conversation and configuration first;
  ask only when the route is unclear or changes. Keep the agreed route across
  follow-ups instead of asking before every iteration.
- During interaction experiments, distinguish a prototype handed back for
  listening from a change ready to commit or review. Run checks directly
  relevant to each small change and prepare it for the agreed testing route.
  Defer documentation edits, generated manuals, and broader verification until
  the behaviour settles or before committing or presenting the change for
  review. State what remains unchecked; do not describe a prototype handoff
  as fully verified. Shared changes or failures can require broader checks
  during iteration.
- A fresh normal profile still loads byte-code: complete the incremental build
  and preflight below before handing it back for a restart. A fresh source-test
  session can skip compilation when it explicitly loads the affected source;
  verify the actual loaded paths. Reloading an existing session must follow the
  live-session rules below. Do not infer source loading merely from a restart.
- During rapid iteration, test source changes with the affected tests first.
  For terminal work, use `make terminal-source-test SELECT=pager` with a
  relevant ERT regexp. This defaults to EAT. For Ghostel add
  `ADAPTER=ghostel GHOSTEL_DIR=/path/to/ghostel`. See `test/README.org`.
  Batch ordinary edits until you need compiled code. Reuse checks that
  still cover the unchanged code and environment.
- Batch documentation generation after the text settles. Code-only fixes
  that do not change public documentation do not need documentation
  regeneration. Keep the final non-mutating documentation review gate and
  the fresh-Emacs verification required below.
- Use the Emacs selected by the ignored `local.mk` and run `make check-emacs`
  before diagnosing compiler failures. Emacsvox requires Emacs 30.2 or newer;
  never compile it with an older system `emacs`. Keep compatibility builds
  in separate checkouts; all platforms use the same Emacs 30.2 minimum.
- After ordinary Lisp edits, prefer `make bytecode-dev` before a fresh
  profile or compiled tests. It batches the terminal stack and other
  eligible modules. Integrations, their prerequisites and the Aural Help
  mode keep separate compilers. Use `make bytecode` for a separate compiler
  per module. Both run `make bytecode-check`, the non-mutating preflight
  that also rejects byte-code from another Emacs version.
- After switching branches, pulling, or changing Lisp macros/public interfaces,
  run `make bytecode-rebuild`; ignored in-tree `.elc` files can otherwise
  survive from the previous source tree. This target removes generated `.elc`
  files and regenerates them; it does not clean source changes.
- Tests deliberately prefer source and therefore do not prove that live
  byte-code is current. Verify in a fresh Emacs after compiling; do not rely on
  reloading one file when compiled dependents may already be resident.
  When testing optional integrations, check the actual loaded file paths and
  versions: an installed package, a sibling checkout, and the live Emacs may
  contain different code even when their version strings match.
- Local `.elc` files are build and preflight inputs only. They are ignored and
  never distributed; releases contain the `.el` sources.
- For behavioral fixes, reproduce the observable failure and add regression
  coverage where it meaningfully protects that behavior. Avoid tests that only
  restate the implementation. Run the affected suite and applicable gates;
  broaden testing when shared behavior changes or failures warrant it. Reuse
  checks that already passed for the same code and environment.
- Run ordinary batch checks in the sandbox. When it blocks local sockets,
  request permission on the first run of checks that need Xvfb or a real
  server connection. Use private test displays and socket directories.
  On WSL, account for native Windows interop before running `make unit-test`.
  It tests the Windows launcher when PowerShell and `wslpath` are available.
  Scope any permission request to the affected check.
- When a bug depends on graphical layout, overlays, wrapping, or focus, include
  a real graphical Emacs check. Mocked visual bounds cannot establish that Emacs
  renders or navigates the live buffer correctly. Report graphical tests skipped
  in batch separately from tests that passed; state any unavailable acceptance
  environment explicitly.
- Finish the applicable build before checks that require current
  byte-code, including `make docs-reference` and
  `make docs-release-check`. Do not run these consumers concurrently with the
  build. A stale-byte-code preflight is a prerequisite failure, not evidence
  that the source fix failed.
- Reports, internal notes, and `AGENTS.md` edits alone do not call for Lisp
  compilation or new tests. The documentation review gate below still applies.

## Agent Shell binding compatibility

- Before adding or changing Agent Shell navigation bindings, and whenever
  upgrading Agent Shell or refreshing its pinned test dependency, compare
  upstream bindings with Emacsvox's Agent Shell navigation, speech-control,
  table, and repeat maps. Recheck the complete overlap on upgrades; a key that
  was free in an earlier release is not permanently reserved for Emacsvox.
- Inspect the actual package paths and versions used by the target session
  and tests, including the proposed upgrade. Check shell and viewport view
  and edit maps, inherited Shell Maker bindings, and contextual permission,
  inline-action, and transient maps. Do not infer compatibility from a sibling
  checkout or version string alone.
- Verify effective bindings in representative buffers as well as source map
  definitions, accounting for keymap precedence and prefix-key conflicts.
  Cover transcript navigation, table entry and exit, viewport viewing, and
  editable input while idle and busy. Navigation letters must remain literal
  input in prompt editors; contextual table prefixes must remain usable.
- Record intentional overrides with their scope, rationale, and an accessible
  way to invoke the displaced upstream action. Report newly introduced
  conflicts and resolve them explicitly; do not silently reassign established
  keys or accept changed bindings merely by updating test expectations.
  Keep behavioral regression coverage for the affected keys in
  `test/emacsvox-agent-shell-tests.el`, run the affected integration checks,
  and update the maintained Agent Shell guide when user-facing bindings change.

## Live Emacs and speech diagnosis

- Identify the affected Emacs PID, server socket, buffer, and its main and
  notification speech processes before changing live state. Several sessions
  may share a profile and window name. Use bounded `emacsclient` requests with
  the selected Emacs toolchain; do not assume the default socket is the target.
- Capture the exact command, text, point, and timing of the failure. For Agent
  Shell, distinguish editable input from submitted transcript text. Point may
  move while the maintainer sends a message; correlate logs or request a small
  reproduction instead of guessing the affected line.
- Trace the path from navigation and source extraction through aural submission,
  Omnivox admission, synthesis, and playback. Read the configured
  `emacsvox-aural-diagnostic-log-file` and the selected launcher's logs; the
  default Omnivox log directory is
  `${XDG_STATE_HOME:-$HOME/.local/state}/emacsvox/omnivox/`.
  Correlate session, process, submission, and dispatch IDs across logs rather
  than relying on timestamps alone. Speech logs may contain complete text;
  quote only what is needed for the diagnosis.
- Separate observation from inference. A live process does not prove a usable
  audio device; completed playback does not prove the maintainer heard it;
  cancelled speech can be normal navigation. Confirm the original interaction
  after recovery, not just a separately submitted test utterance.
- Keep live probes temporary and limited to the affected buffer or process.
  Remove hooks, advice, and timers when finished, or give a waiting probe a
  bounded lifetime. Preserve buffers, point, draft input, and unrelated sessions.
  Once recovery is authorized, perform it without repeatedly asking; terminating
  Emacs still requires authorization for that action.
- Verify compiled changes in a fresh Emacs before applying them live. For a
  narrow change whose callers remain compatible, use the integration's existing
  reload path if it supports one. Changes to macros, interfaces, or dependent
  loaded code need a fresh profile; do not claim a partial reload proves them.

## Versioning and releases

- `VERSION` is the canonical release identifier; accepted calendar-versioning
  policy is recorded under `docs/adr/`. Run `make version-check` after changing
  it, package metadata, or the current NEWS heading. During development,
  `etc/NEWS` uses the accepted `Unreleased` heading and published notes remain
  in `etc/NEWS-VERSION`; every release gate requires the current NEWS heading
  to equal `VERSION`. In a separate clean
  release worktree, run `make bytecode-rebuild`; `make release-artifact` then
  runs the guarded release gate and records the checked source commit. Inspect
  it before `make release-tag` and `make release-publish`. Never tag or push
  around a failed gate. Release tags are annotated but unsigned as recorded in
  the accepted release-tag ADR; do not add or bypass ad hoc signing behavior.
  Treat release preparation and release publication as separate approvals:
  never create or push a release tag, or run
  `make release-publish`, without fresh explicit user permission naming the
  release. A general instruction to continue, commit, push a branch, or publish
  documentation is not permission to publish a tagged release. Publication
  derives the GitHub repository from `RELEASE_REMOTE`; do not rely on the
  GitHub CLI's implicit remote selection when a fork also has an upstream.

## Documentation

- Follow `docs/manual/EDITORIAL_STYLE.org` for maintained manual prose.
  Read the complete affected chapter and related chapters before substantive
  changes. Integrate new information into the narrative, revise surrounding
  passages, and consolidate repeated explanations rather than appending notes.
  After editing, review the chapter for technical accuracy, audible behaviour,
  continuity, and stable Info navigation and links.
- Reports and internal notes do not require an Emacsvox build. The maintained
  manual source is `docs/manual/emacsvox.org`, its included user chapters under
  `docs/manual/chapters/`, and its final developer guide under
  `docs/developer/`. Follow the audience boundary in the accepted documentation
  ADRs. Iterate with `make docs-org-preview`; it lints and exports Org to
  Texinfo, Info, and HTML below ignored
  `.docs-preview/org-manual/` without loading Emacsvox. Run `make docs-update`
  once the text settles to update the tracked generated Texinfo body and Info
  artifacts; never edit those generated files directly. For retained Texinfo
  manuals, use `make docs-preview DOCS_MANUAL=...`.
- When public Lisp documentation changes, first bring byte-code current under
  the rules above, then run `make docs-reference`; `make docs-generate` remains
  the comprehensive update.
- Before review, merge, or deployment, run the non-mutating
  `make docs-release-check` (`make docs-check` is a compatibility alias). Use
  `make docs-publish` only for an explicit preview directory. Publish the public
  manual from a clean, committed source worktree with `make docs-publish-pages
  DOCS_PUBLISH_DIR=/path/to/gh-pages-worktree`; it validates and publishes one
  staged render and records source and toolchain provenance. Documentation
  targets never commit or push: inspect and commit the `gh-pages` worktree
  separately. Run `make docs-check-external` only when network link checking is
  intended.

## Omnivox builds and installers

- During iteration, run affected source tests first and defer Windows staging
  until the slice settles or native testing is needed. Lisp-only changes do
  not require an Omnivox rebuild when the selected runtime already supports
  them. Reuse passing checks for unchanged code and environment; run broader
  checks when shared behaviour changes and complete applicable gates before
  review. Batch documentation generation at meaningful checkpoints. Identify
  the actual runtime used for testing and distinguish automated execution
  checks from listening acceptance.
- `make windows-omnivox` is the reproducible clean-release path. For local
  testing from dirty Emacsvox or Omnivox worktrees, use
  `make windows-omnivox-dev`; it records both tracked-diff hashes in provenance.
  When only the main Rust server or its main-only audio output changed and a
  verified development runtime is already staged, prefer
  `make windows-omnivox-main-dev`. It rebuilds only `omnivox.exe`, records the
  reused payload identity, and rejects helper, protocol, dependency,
  toolchain, or companion changes. Use the full development target whenever
  that guard rejects reuse; release builds always use the clean full target.
- Future optimization, not yet implemented: add a separate cached full
  development build for changes that cannot use main-only staging. Currently
  `windows-omnivox-dev` delegates to the clean release recipe, deleting its
  build cache and rebuilding helpers. The development route should retain
  compilation results, rebuild affected components, and invalidate reuse
  when protocol, dependency, toolchain or companion inputs change. Preserve
  source/diff provenance, payload verification and native smoke checks; test
  cache invalidation before adopting it. Keep release builds clean and
  reproducible. Until this route exists, follow the targets above without
  bypassing their guards.
- The ordinary WSL2 binary-install route is `bin/emacsvox-wsl-install`; its
  pinned inputs and hashes live in `etc/wsl-install.conf`. Treat both as release
  tooling, keep the installer per-user, and run its isolated x64/ARM64 tests
  plus one real newly pinned archive check before changing the public guide.
- Do not bypass the Omnivox release target manually or clean either repository
  to make the release guard pass.
