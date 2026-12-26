module Effect.ViewerStyle exposing (view)

{-| How the test viewer looks.

Your app's own stylesheets are on the page too, so everything here is inside `.e2e-viewer` and starts by undoing what they do to buttons, inputs and headings.

-}

import Html exposing (Html)


view : Html msg
view =
    Html.node "style" [] [ Html.text css ]


css : String
css =
    """
body { margin: 0; }
.e2e-viewer {
    --e2e-back: #12151c;
    --e2e-panel: #191d26;
    --e2e-raised: #242a36;
    --e2e-line: #2f3745;
    --e2e-text: #e4e8ef;
    --e2e-soft: #a5afc0;
    --e2e-accent: #7dd3fc;
    --e2e-accent-back: #1d3644;
    --e2e-pass: #86efac;
    --e2e-fail: #ff9c94;
    --e2e-fail-back: #3b1f24;
    --e2e-hand: #f26430;
    position: fixed;
    inset: 0;
    z-index: 9999;
    display: flex;
    flex-direction: column;
    box-sizing: border-box;
    background: var(--e2e-back);
    color: var(--e2e-text);
    color-scheme: dark;
    font: 400 13px/1.4 system-ui, -apple-system, "Segoe UI", Roboto, sans-serif;
    letter-spacing: normal;
    text-align: left;
    accent-color: var(--e2e-accent);
    scrollbar-color: #465064 transparent;
    -webkit-font-smoothing: antialiased;
}
.e2e-viewer *, .e2e-viewer *::before, .e2e-viewer *::after { box-sizing: border-box; }
.e2e-viewer ::selection { background: #2c6482; color: #fff; }
.e2e-viewer svg { display: block; flex: none; }
.e2e-viewer button, .e2e-viewer input {
    appearance: none;
    margin: 0;
    padding: 0;
    border: 0;
    border-radius: 0;
    background: none;
    box-shadow: none;
    color: inherit;
    font: inherit;
    letter-spacing: inherit;
    text-align: left;
    text-transform: none;
    min-width: 0;
    min-height: 0;
    width: auto;
}
.e2e-viewer button { cursor: pointer; }
.e2e-viewer button:focus-visible, .e2e-viewer input:focus-visible {
    outline: 2px solid var(--e2e-accent);
    outline-offset: -2px;
}
.e2e-viewer h1, .e2e-viewer h2, .e2e-viewer p, .e2e-viewer ol, .e2e-viewer ul, .e2e-viewer pre {
    margin: 0;
    padding: 0;
    color: inherit;
    font: inherit;
    letter-spacing: inherit;
    text-transform: none;
    list-style: none;
}

/* Toolbar */
.e2e-viewer .e2e-bar {
    display: flex;
    flex: none;
    align-items: center;
    gap: 8px;
    height: 44px;
    padding: 0 8px;
    background: var(--e2e-panel);
    border-bottom: 1px solid var(--e2e-line);
}
.e2e-viewer .e2e-button {
    display: inline-flex;
    flex: none;
    align-items: center;
    gap: 6px;
    height: 28px;
    padding: 0 10px;
    border-radius: 6px;
    color: var(--e2e-soft);
    white-space: nowrap;
    transition: background-color 150ms, color 150ms;
}
.e2e-viewer .e2e-button:hover { background: var(--e2e-raised); color: var(--e2e-text); }
.e2e-viewer .e2e-button:active { background: var(--e2e-line); }
.e2e-viewer .e2e-button[aria-pressed="true"] { background: var(--e2e-accent-back); color: var(--e2e-accent); }
.e2e-viewer .e2e-button:disabled { color: #667083; background: none; cursor: default; }
.e2e-viewer .e2e-icon-button { width: 28px; padding: 0; justify-content: center; }
.e2e-viewer .e2e-path {
    display: flex;
    flex: 1;
    align-items: center;
    gap: 6px;
    min-width: 0;
    color: var(--e2e-soft);
}
.e2e-viewer .e2e-path svg { opacity: 0.7; }
.e2e-viewer .e2e-path-group { flex: 0 1 auto; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.e2e-viewer .e2e-path h1 {
    flex: 0 1 auto;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    color: var(--e2e-text);
    font-weight: 600;
}
.e2e-viewer .e2e-clock { flex: none; color: var(--e2e-soft); font-variant-numeric: tabular-nums; padding: 0 4px; }
.e2e-viewer .e2e-toggles { display: flex; flex: none; gap: 4px; }

/* A choice between two */
.e2e-viewer .e2e-choice {
    display: inline-flex;
    flex: none;
    padding: 2px;
    border-radius: 7px;
    background: var(--e2e-back);
}
.e2e-viewer .e2e-choice .e2e-button { height: 24px; border-radius: 5px; }

/* Panels */
.e2e-viewer .e2e-body { display: flex; flex: 1; min-height: 0; }
.e2e-viewer .e2e-panel { display: flex; flex: none; flex-direction: column; min-height: 0; background: var(--e2e-panel); }
.e2e-viewer .e2e-panel-steps { border-right: 1px solid var(--e2e-line); }
.e2e-viewer .e2e-panel-model { border-left: 1px solid var(--e2e-line); }
.e2e-viewer .e2e-panel-top {
    display: flex;
    flex: none;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px;
    min-height: 44px;
    padding: 6px 8px;
    border-bottom: 1px solid var(--e2e-line);
}
.e2e-viewer .e2e-main { display: flex; flex: 1; flex-direction: column; min-width: 0; }
.e2e-viewer .e2e-is-narrow { flex-direction: column; }
.e2e-viewer .e2e-is-narrow .e2e-main { flex: none; order: -1; }
.e2e-viewer .e2e-is-narrow .e2e-panel { flex: 1; border: 0; border-top: 1px solid var(--e2e-line); }

/* Step list */
.e2e-viewer .e2e-list { flex: 1; min-height: 0; overflow-y: auto; padding: 6px 0 16px; overscroll-behavior: contain; outline: none; }
.e2e-viewer .e2e-step {
    display: grid;
    grid-template-columns: 28px 14px minmax(0, 1fr) auto;
    align-items: center;
    gap: 8px;
    width: 100%;
    min-height: 28px;
    padding: 3px 10px 3px 4px;
    transition: background-color 120ms;
}
.e2e-viewer .e2e-step:hover { background: var(--e2e-raised); }
.e2e-viewer .e2e-step[aria-current] { background: var(--e2e-accent-back); }
.e2e-viewer .e2e-step-number { color: var(--e2e-soft); font-size: 12px; font-variant-numeric: tabular-nums; text-align: right; }
.e2e-viewer .e2e-step-icon { color: var(--e2e-soft); }
.e2e-viewer .e2e-step[aria-current] .e2e-step-number, .e2e-viewer .e2e-step[aria-current] .e2e-step-icon { color: var(--e2e-accent); }
.e2e-viewer .e2e-step-text { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.e2e-viewer .e2e-step-check .e2e-step-text { color: var(--e2e-soft); }
.e2e-viewer .e2e-step-who { max-width: 84px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; color: var(--e2e-soft); font-size: 12px; }
.e2e-viewer .e2e-failed, .e2e-viewer .e2e-step.e2e-failed .e2e-step-icon, .e2e-viewer .e2e-step.e2e-failed .e2e-step-text { color: var(--e2e-fail); }
.e2e-viewer .e2e-group { font-weight: 600; }
.e2e-viewer .e2e-later { padding: 6px 10px 2px 54px; color: var(--e2e-soft); font-size: 12px; }
.e2e-viewer .e2e-more { padding: 4px 8px; }
.e2e-viewer .e2e-code { color: #a9d9f5; }
.e2e-viewer .e2e-quoted { color: #a6e9bd; }

/* What's happening in this step */
.e2e-viewer .e2e-now { display: flex; flex: none; align-items: center; gap: 8px; height: 44px; padding: 0 8px; }
.e2e-viewer .e2e-count { flex: none; min-width: 52px; text-align: center; color: var(--e2e-soft); font-variant-numeric: tabular-nums; }
.e2e-viewer .e2e-count b { color: var(--e2e-text); font-weight: 600; }
.e2e-viewer .e2e-now-text { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; font-size: 14px; }
.e2e-viewer .e2e-now-more { color: var(--e2e-soft); }
.e2e-viewer .e2e-error {
    display: flex;
    flex: none;
    gap: 10px;
    margin: 0 8px;
    padding: 10px 12px;
    border-radius: 8px;
    background: var(--e2e-fail-back);
    color: var(--e2e-fail);
    overflow: auto;
}
.e2e-viewer .e2e-error svg { margin-top: 1px; }
.e2e-viewer .e2e-error pre { min-width: 0; white-space: pre-wrap; overflow-wrap: anywhere; color: #ffd9d5; }

/* Everyone's screen */
.e2e-viewer .e2e-stage { position: relative; flex: none; overflow: hidden; }
.e2e-viewer .e2e-client { position: absolute; color: var(--e2e-soft); }
.e2e-viewer .e2e-client-name { display: flex; align-items: center; gap: 8px; height: 24px; white-space: nowrap; }
.e2e-viewer .e2e-client-name b { flex: none; max-width: 100%; overflow: hidden; text-overflow: ellipsis; color: var(--e2e-text); font-weight: 600; }
.e2e-viewer .e2e-client-name span { min-width: 0; overflow: hidden; text-overflow: ellipsis; font-size: 12px; }
.e2e-viewer .e2e-client.e2e-is-acting .e2e-client-name b { color: var(--e2e-accent); }
.e2e-viewer .e2e-screen { display: block; position: relative; overflow: hidden; border-radius: 6px; background: #fff; }
.e2e-viewer .e2e-client:hover .e2e-screen { box-shadow: 0 0 0 2px #5b677c; }
.e2e-viewer .e2e-client.e2e-is-acting .e2e-screen { box-shadow: 0 0 0 2px var(--e2e-accent); }
.e2e-viewer .e2e-client.e2e-is-gone .e2e-screen { background: var(--e2e-panel); }
.e2e-viewer .e2e-client:focus-visible { outline-offset: 4px; border-radius: 4px; }
.e2e-viewer .e2e-screen iframe { display: block; border: 0; transform-origin: 0 0; pointer-events: none; }
.e2e-viewer .e2e-empty { display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 12px; height: 100%; padding: 24px; color: var(--e2e-soft); text-align: center; }

/* Play */
.e2e-viewer .e2e-play { width: 82px; background: var(--e2e-raised); color: var(--e2e-text); }
.e2e-viewer .e2e-play:hover { background: var(--e2e-line); }
.e2e-viewer .e2e-speed { width: 36px; padding: 0; justify-content: center; font-variant-numeric: tabular-nums; }

/* The pointer, which is the same size however small the screens are */
.e2e-viewer .e2e-client.e2e-is-acting .e2e-screen { transition: box-shadow 250ms; }
.e2e-viewer .e2e-is-playing .e2e-client.e2e-is-acting .e2e-screen { box-shadow: 0 0 0 2px var(--e2e-hand), 0 0 28px 2px rgb(242 100 48 / 0.5); }
.e2e-viewer .e2e-is-playing .e2e-client.e2e-is-acting .e2e-client-name b { color: #ff9d78; }
.e2e-viewer .e2e-target {
    position: absolute;
    border: 2px solid var(--e2e-hand);
    border-radius: 7px;
    box-shadow: 0 0 0 1px rgb(255 255 255 / 0.85);
    pointer-events: none;
    animation: e2e-appear 180ms ease-out;
}
.e2e-viewer .e2e-pointer {
    position: absolute;
    top: 0;
    left: 0;
    width: 0;
    height: 0;
    pointer-events: none;
    transition-property: transform, opacity;
    transition-timing-function: cubic-bezier(0.35, 0, 0.15, 1);
    animation: e2e-appear 180ms ease-out;
}
.e2e-viewer .e2e-pointer.e2e-is-idle { opacity: 0; }
.e2e-viewer .e2e-pointer svg {
    position: absolute;
    top: -3px;
    left: -3px;
    overflow: visible;
    filter: drop-shadow(0 1px 2px rgb(0 0 0 / 0.45));
    transform-origin: 3px 3px;
    transition: transform 110ms ease-out;
}
.e2e-viewer .e2e-pointer.e2e-is-down svg { transform: scale(0.8); }
.e2e-viewer .e2e-ripple {
    position: absolute;
    top: -22px;
    left: -22px;
    width: 44px;
    height: 44px;
    border: 3px solid var(--e2e-hand);
    border-radius: 50%;
    background: rgb(242 100 48 / 0.3);
    opacity: 0;
    animation: e2e-ripple 480ms cubic-bezier(0.16, 1, 0.3, 1);
}
.e2e-viewer .e2e-key {
    position: absolute;
    top: 20px;
    left: 16px;
    padding: 2px 8px;
    border-radius: 6px;
    background: var(--e2e-hand);
    box-shadow: 0 0 0 1.5px #fff, 0 2px 6px rgb(0 0 0 / 0.4);
    color: #1c0d06;
    font-weight: 600;
    white-space: nowrap;
}
.e2e-viewer .e2e-pointer.e2e-is-down .e2e-key { transform: translateY(1px); box-shadow: 0 0 0 1.5px #fff; }

/* Notes that say what the steps are for */
.e2e-viewer .e2e-notes { position: absolute; inset: 0; pointer-events: none; }
.e2e-viewer .e2e-note {
    position: absolute;
    top: 0;
    left: 0;
    display: flex;
    flex-direction: column;
    justify-content: center;
    box-sizing: border-box;
    padding: 12px 16px;
    border-radius: 14px;
    background: #fff;
    box-shadow: 0 0 0 1px rgb(13 17 25 / 0.14), 0 6px 20px rgb(0 0 0 / 0.4);
    color: #3b4659;
    font-size: 15px;
    line-height: 21px;
    text-align: left;
    animation: e2e-appear 220ms ease-out;
    transition: transform 280ms cubic-bezier(0.35, 0, 0.15, 1);
}
.e2e-viewer .e2e-note strong { color: #12151c; font-weight: 650; }
.e2e-viewer .e2e-note p { margin: 0; }
.e2e-viewer .e2e-arrow { position: absolute; top: 0; left: 0; width: 100%; height: 100%; overflow: visible; fill: none; stroke-linecap: round; stroke-linejoin: round; animation: e2e-appear 220ms ease-out; }
.e2e-viewer .e2e-arrow-edge { stroke: #12151c; stroke-width: 7; }
.e2e-viewer .e2e-arrow-line { stroke: #fff; stroke-width: 3.5; }
@keyframes e2e-appear { from { opacity: 0; } }
@keyframes e2e-ripple { from { opacity: 1; transform: scale(0.2); } 60% { opacity: 0.7; } to { opacity: 0; transform: scale(1); } }
@keyframes e2e-ripple-still { from, 60% { opacity: 1; } to { opacity: 0; } }

/* Model */
.e2e-viewer .e2e-model { flex: 1; min-height: 0; overflow: auto; padding: 10px 12px 24px; font: 12px/1.5 ui-monospace, "SF Mono", Menlo, Consolas, monospace; white-space: pre; }
.e2e-viewer .e2e-model-note { flex: none; padding: 8px 12px; border-bottom: 1px solid var(--e2e-line); color: var(--e2e-soft); }
.e2e-viewer .e2e-model-note span { padding: 1px 4px; border-radius: 3px; color: var(--e2e-text); }

/* Timeline */
.e2e-viewer .e2e-timeline { display: flex; flex: none; overflow-x: hidden; overflow-y: auto; background: var(--e2e-panel); border-top: 1px solid var(--e2e-line); }
.e2e-viewer .e2e-timeline-names { position: relative; flex: none; width: 104px; }
.e2e-viewer .e2e-timeline-name {
    position: absolute;
    left: 0;
    width: 104px;
    height: 26px;
    padding: 0 8px 0 12px;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    color: var(--e2e-soft);
}
.e2e-viewer .e2e-timeline-name:hover { background: var(--e2e-raised); color: var(--e2e-text); }
.e2e-viewer .e2e-timeline-name[aria-pressed="true"] { color: var(--e2e-text); font-weight: 600; }
.e2e-viewer .e2e-timeline-events { cursor: pointer; outline: none; }
.e2e-viewer .e2e-mark { position: absolute; pointer-events: none; }
.e2e-viewer .e2e-mark svg { background: var(--e2e-panel); border-radius: 5px; }

/* Every test */
.e2e-viewer .e2e-tests { flex: 1; min-height: 0; overflow-y: auto; padding: 16px 8px 48px; }
.e2e-viewer .e2e-tests-inner { max-width: 880px; margin: 0 auto; }
.e2e-viewer .e2e-section { margin-bottom: 28px; }
.e2e-viewer .e2e-section-title { display: flex; justify-content: space-between; gap: 16px; padding: 0 12px 8px; font-size: 14px; font-weight: 600; }
.e2e-viewer .e2e-section-title span { color: var(--e2e-soft); font-size: 13px; font-weight: 400; font-variant-numeric: tabular-nums; }
.e2e-viewer .e2e-test {
    display: grid;
    grid-template-columns: 16px minmax(0, 1fr);
    gap: 4px 10px;
    width: 100%;
    padding: 8px 12px;
    border-radius: 6px;
    font-size: 14px;
    transition: background-color 120ms;
}
.e2e-viewer .e2e-test:hover { background: var(--e2e-raised); }
.e2e-viewer .e2e-test:active { background: var(--e2e-line); }
.e2e-viewer .e2e-test-status { padding-top: 2px; color: #7b879b; }
.e2e-viewer .e2e-test-status.e2e-passed { color: var(--e2e-pass); }
.e2e-viewer .e2e-test-status.e2e-failed { color: var(--e2e-fail); }
.e2e-viewer .e2e-test pre {
    grid-column: 2;
    max-height: 9em;
    overflow: hidden;
    color: var(--e2e-fail);
    font-size: 13px;
    white-space: pre-wrap;
    overflow-wrap: anywhere;
}
.e2e-viewer .e2e-search {
    display: flex;
    align-items: center;
    flex: 0 1 280px;
    min-width: 120px;
    margin-left: auto;
    gap: 6px;
    height: 30px;
    padding: 0 10px;
    border: 1px solid #56627a;
    border-radius: 6px;
    background: var(--e2e-back);
    color: var(--e2e-soft);
}
.e2e-viewer .e2e-search:focus-within { border-color: var(--e2e-accent); }
.e2e-viewer .e2e-search input { flex: 1; color: var(--e2e-text); outline: none; }
.e2e-viewer .e2e-search input::placeholder { color: var(--e2e-soft); opacity: 1; }
.e2e-viewer .e2e-summary { color: var(--e2e-soft); white-space: nowrap; font-variant-numeric: tabular-nums; }

@media (max-width: 1100px) {
    .e2e-viewer .e2e-toggles .e2e-button { width: 32px; padding: 0; justify-content: center; }
    .e2e-viewer .e2e-toggles .e2e-button span { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); }
}
@media (max-width: 760px) {
    .e2e-viewer .e2e-path-group, .e2e-viewer .e2e-path-group + svg, .e2e-viewer .e2e-clock, .e2e-viewer .e2e-toggle-timeline, .e2e-viewer .e2e-home span { display: none; }
    .e2e-viewer .e2e-button { height: 36px; }
    .e2e-viewer .e2e-choice .e2e-button { height: 32px; }
    .e2e-viewer .e2e-icon-button, .e2e-viewer .e2e-toggles .e2e-button { width: 36px; }
    .e2e-viewer .e2e-step { min-height: 40px; }
    .e2e-viewer .e2e-now { flex-wrap: wrap; align-content: center; gap: 2px 4px; height: 72px; }
    .e2e-viewer .e2e-play { position: relative; width: 40px; padding: 0; justify-content: center; }
    .e2e-viewer .e2e-play span { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); }
    .e2e-viewer .e2e-now .e2e-button { height: 32px; }
    .e2e-viewer .e2e-now .e2e-choice .e2e-button { height: 28px; }
    .e2e-viewer .e2e-now-text { order: 1; flex: 0 0 100%; padding: 0 4px; line-height: 24px; }
    .e2e-viewer .e2e-now .e2e-choice { margin-left: auto; }
    .e2e-viewer .e2e-search { height: 36px; }
    .e2e-viewer .e2e-search input { font-size: 16px; }
}
@media (prefers-reduced-motion: reduce) {
    .e2e-viewer * { transition: none !important; }
    .e2e-viewer .e2e-ripple { animation: e2e-ripple-still 480ms linear; }
}
"""
