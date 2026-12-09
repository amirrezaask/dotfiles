"use strict";(()=>{function K(a,e){switch(e?.pendingInteraction?.kind){case"approval":return{rank:0,tone:"awaiting",label:"Approval"};case"plan-review":return{rank:0,tone:"awaiting",label:"Review"};case"question":return{rank:0,tone:"awaiting",label:"Question"}}if(e?.running??a.running)return{rank:1,tone:"running",label:"Running"};if(e?.completionUnread)return{rank:2,tone:"done",label:"Finished"}}function _(a){return a.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===a.cwd)?.worktree.branch}function ne(a,e){let r=Math.floor((e-a)/6e4);return r<1?"Now":r<60?`${r}m`:r<1440?`${Math.floor(r/60)}h`:r<20160?`${Math.floor(r/1440)}d`:new Date(a).toLocaleDateString(void 0,{month:"short",day:"numeric"})}function se(a,e){return K(a,e.statuses.get(a.id))?.rank??3}function ae(a,e,r){let o=r.pinned.indexOf(a.id),k=r.pinned.indexOf(e.id),S=o===-1?Number.POSITIVE_INFINITY:o,u=k===-1?Number.POSITIVE_INFINITY:k;if(S!==u)return S-u;let W=se(a,r)-se(e,r);return W!==0?W:e.updatedAt-a.updatedAt}function re(a,e){let r={running:0,awaiting:0,unread:0},o,k={awaiting:0,running:1,done:2};for(let S of a){let u=K(S,e.statuses.get(S.id));u!==void 0&&(u.tone==="awaiting"?r.awaiting+=1:u.tone==="running"?r.running+=1:r.unread+=1,(o===void 0||k[u.tone]<k[o.tone])&&(o=u))}return r.attention=o,r}function Le(a,e,r){if(r.length===0)return!0;let o=`${e.title} ${e.path??""} ${a.displayTitle} ${_(a)??""}`.toLowerCase();return r.every(k=>o.includes(k))}function q(a,e,r){let o={statuses:r.statuses,pinned:r.pinned},k=new Set(a.archivedSessionIds),S=r.query.trim().toLowerCase().split(/\s+/u).filter(Boolean),u=new Map,W=new Map;for(let c of a.items){let s={id:`workspace:${c.workspaceId}`,workspaceId:c.workspaceId,title:c.title,path:c.path,sessions:[]};for(let p of c.sessionIds)W.set(p,s);u.set(s.id,s)}for(let c of e.ids){let s=e.byId[c];if(!s||s.origin==="subagent")continue;let p=k.has(c);if(p&&!r.showArchived||s.blank&&!s.retainedBy.mainView&&!p)continue;let g=s.cwd,b=`folder:${g??""}`,A=W.get(c)??u.get(b)??{id:b,title:g?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:g,sessions:[]};Le(s,A,S)&&(A.sessions.push(s),u.set(A.id,A))}let B=[...u.values()].flatMap(c=>c.sessions.length===0&&(c.workspaceId===void 0||S.length>0||r.flat)?[]:(c.sessions.sort((s,p)=>ae(s,p,o)),[c]));if(r.flat){let c=B.flatMap(s=>s.sessions);return c.sort((s,p)=>ae(s,p,o)),[{id:"flat",title:"Recently updated",sessions:c}]}return B}function ie(a,e){return e>=a.length?{visible:a,hidden:0}:{visible:a.slice(0,e),hidden:a.length-e}}function oe(a){return a.reduce((e,r)=>e+r.sessions.length,0)}var Y=`/*
 * Threads sidebar styling. The plugin owns only the sidebar.workspaces seat;
 * the stock shell keeps its brand row, New Session and Settings. No :has()
 * selectors reach outside this subtree, so a DSH layout change cannot blank
 * the section.
 */
.dsh-threads-frame {
  display: flex;
  flex: 1 1 auto;
  height: 100%;
  min-height: 0;
  min-width: 0;
}

.dsh-threads {
  --threads-ink: var(--dsw-alias-label-primary, CanvasText);
  --threads-muted: var(--dsw-alias-label-tertiary, #8a8a94);
  --threads-line: var(--dsw-alias-border-l1, rgba(128, 128, 140, 0.18));
  --threads-hover: var(--dsw-alias-interactive-bg-hover, rgba(128, 128, 140, 0.1));
  --threads-active: var(--dsw-alias-interactive-bg-active, rgba(128, 128, 140, 0.16));
  --threads-accent: var(--dsw-alias-state-business-primary, #4c8dff);
  --threads-await: var(--dsw-alias-state-warn-primary, #d79b26);
  --threads-done: var(--dsw-alias-state-success-primary, #2fa36b);
  --threads-danger: var(--dsw-alias-state-error-primary, #e5484d);
  --threads-radius: var(--dsw-radius-sm, 6px);
  --threads-row: 42px;

  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  min-height: 0;
  min-width: 0;
  height: 100%;
  color: var(--threads-ink);
  font-size: 13px;
  line-height: 1.35;
  -webkit-font-smoothing: antialiased;
}

.dsh-threads svg {
  flex: none;
}

/* ---------- search ---------- */
.dsh-threads-search {
  display: flex;
  flex: none;
  align-items: center;
  gap: 7px;
  margin: 8px 10px 6px;
  padding: 0 8px;
  height: 30px;
  border: 1px solid var(--threads-line);
  border-radius: var(--threads-radius);
  color: var(--threads-muted);
  transition: border-color 140ms ease, background-color 140ms ease;
}

.dsh-threads-search:focus-within {
  border-color: var(--threads-accent);
  background: var(--threads-hover);
}

.dsh-threads-search-icon {
  color: var(--threads-muted);
}

.dsh-threads-search-input {
  flex: 1 1 auto;
  min-width: 0;
  border: 0;
  padding: 0;
  background: none;
  color: inherit;
  font: inherit;
  font-size: 12px;
  outline: none;
}

.dsh-threads-search-input::placeholder {
  color: var(--threads-muted);
}

.dsh-threads-search-input::-webkit-search-cancel-button {
  appearance: none;
}

.dsh-threads-kbd {
  flex: none;
  padding: 1px 4px;
  border: 1px solid var(--threads-line);
  border-radius: 4px;
  color: var(--threads-muted);
  font: 500 10px/1.4 ui-monospace, SFMono-Regular, Menlo, monospace;
  opacity: 0.8;
}

/* ---------- scroll area ---------- */
.dsh-threads-body {
  flex: 1 1 auto;
  min-height: 0;
  overflow-y: auto;
  overscroll-behavior: contain;
  padding: 2px 8px 8px;
  scrollbar-width: thin;
}

.dsh-threads-body::-webkit-scrollbar {
  width: 8px;
}

.dsh-threads-body::-webkit-scrollbar-thumb {
  border: 2px solid transparent;
  border-radius: 8px;
  background-clip: padding-box;
  background-color: var(--threads-line);
}

/* ---------- flat section label ---------- */
.dsh-threads-section {
  display: flex;
  align-items: center;
  justify-content: space-between;
  margin: 4px 4px 2px;
  padding: 0 2px;
  color: var(--threads-muted);
}

.dsh-threads-section h2 {
  margin: 0;
  font-size: 10.5px;
  font-weight: 600;
  letter-spacing: 0.08em;
  text-transform: uppercase;
}

/* ---------- group ---------- */
.dsh-threads-group {
  margin-bottom: 2px;
}

.dsh-threads-group-head {
  display: flex;
  align-items: center;
  gap: 4px;
  height: 28px;
  padding: 0 2px 0 3px;
  border-radius: var(--threads-radius);
}

.dsh-threads-group-head:hover {
  background: var(--threads-hover);
}

.dsh-threads-group-toggle {
  display: flex;
  flex: 1 1 auto;
  align-items: center;
  gap: 5px;
  min-width: 0;
  height: 100%;
  border: 0;
  padding: 0;
  background: none;
  color: var(--threads-muted);
  font: inherit;
  cursor: pointer;
  text-align: start;
}

.dsh-threads-group-toggle:focus-visible {
  outline: 2px solid var(--threads-accent);
  outline-offset: 1px;
  border-radius: 4px;
}

.dsh-threads-chevron {
  flex: none;
  rotate: 0deg;
  transition: rotate 140ms ease;
}

.dsh-threads-group[data-collapsed="true"] .dsh-threads-chevron {
  rotate: -90deg;
}

.dsh-threads-group-name {
  min-width: 0;
  overflow: hidden;
  color: var(--threads-muted);
  font-size: 10.5px;
  font-weight: 600;
  letter-spacing: 0.08em;
  text-overflow: ellipsis;
  text-transform: uppercase;
  white-space: nowrap;
}

.dsh-threads-group-state {
  display: inline-flex;
  flex: none;
  align-items: center;
  gap: 4px;
  padding-inline: 2px;
}

.dsh-threads-state-dot {
  width: 6px;
  height: 6px;
  border-radius: 50%;
  background: var(--threads-muted);
}

.dsh-threads-state-dot[data-tone="awaiting"] {
  background: var(--threads-await);
}

.dsh-threads-state-dot[data-tone="running"] {
  background: var(--threads-accent);
}

.dsh-threads-state-dot[data-tone="done"] {
  background: var(--threads-done);
}

.dsh-threads-group-count {
  color: var(--threads-muted);
  font-size: 11px;
  font-variant-numeric: tabular-nums;
  opacity: 0.9;
}

.dsh-threads-group-count[data-tone="awaiting"] {
  color: var(--threads-await);
  font-weight: 600;
  opacity: 1;
}

.dsh-threads-group-count[data-tone="running"] {
  color: var(--threads-accent);
  font-weight: 600;
  opacity: 1;
}

/* ---------- rows ---------- */
.dsh-threads-list {
  display: flex;
  flex-direction: column;
  gap: 1px;
  margin: 1px 0 4px;
  padding: 0;
  list-style: none;
}

.dsh-threads-list-nested {
  margin-inline-start: 0;
}

.dsh-threads-row {
  position: relative;
  display: flex;
  align-items: stretch;
  min-width: 0;
  border-radius: var(--threads-radius);
}

.dsh-threads-row:hover {
  background: var(--threads-hover);
}

.dsh-threads-row[data-active="true"] {
  background: var(--threads-active);
}

.dsh-threads-row-main {
  display: flex;
  flex: 1 1 auto;
  align-items: center;
  gap: 8px;
  min-width: 0;
  min-height: var(--threads-row);
  border: 0;
  padding: 4px 8px 4px 10px;
  background: none;
  color: inherit;
  font: inherit;
  text-align: start;
  cursor: pointer;
}

.dsh-threads-row-main:focus-visible {
  outline: 2px solid var(--threads-accent);
  outline-offset: -2px;
  border-radius: var(--threads-radius);
}

.dsh-threads-rail {
  flex: none;
  align-self: stretch;
  width: 2px;
  border-radius: 2px;
  background: transparent;
  transition: background-color 140ms ease;
}

.dsh-threads-row[data-state="awaiting"] .dsh-threads-rail {
  background: var(--threads-await);
}

.dsh-threads-row[data-state="running"] .dsh-threads-rail {
  background: var(--threads-accent);
}

.dsh-threads-row[data-state="done"] .dsh-threads-rail {
  background: var(--threads-done);
}

.dsh-threads-row[data-state="running"] .dsh-threads-rail {
  animation: dsh-threads-pulse 1.8s ease-in-out infinite;
}

@keyframes dsh-threads-pulse {
  50% {
    opacity: 0.35;
  }
}

.dsh-threads-row-text {
  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  gap: 1px;
  min-width: 0;
}

.dsh-threads-row-title {
  overflow: hidden;
  font-size: 12.5px;
  font-weight: 500;
  letter-spacing: -0.005em;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.dsh-threads-row[data-active="true"] .dsh-threads-row-title {
  font-weight: 600;
}

.dsh-threads-row-meta {
  display: flex;
  align-items: center;
  gap: 4px;
  min-width: 0;
  overflow: hidden;
  color: var(--threads-muted);
  font-size: 10.5px;
  white-space: nowrap;
}

.dsh-threads-project {
  overflow: hidden;
  text-overflow: ellipsis;
}

.dsh-threads-branch {
  display: inline-flex;
  align-items: center;
  gap: 3px;
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
}

.dsh-threads-dot {
  opacity: 0.5;
}

.dsh-threads-row-tail {
  display: flex;
  flex: none;
  align-items: center;
  justify-content: flex-end;
  min-width: 0;
  padding-inline-end: 2px;
}

.dsh-threads-pinned {
  color: var(--threads-muted);
  opacity: 0.75;
}

/* Hovering reveals per-row actions in place of the tail. */
.dsh-threads-row-actions {
  position: absolute;
  inset-block: 0;
  inset-inline-end: 4px;
  display: none;
  align-items: center;
  gap: 2px;
  padding-inline-start: 12px;
  background: linear-gradient(to right, transparent, var(--threads-hover) 18%);
}

.dsh-threads-row:hover .dsh-threads-row-actions,
.dsh-threads-row:focus-within .dsh-threads-row-actions {
  display: flex;
}

.dsh-threads-row:hover .dsh-threads-row-tail,
.dsh-threads-row:focus-within .dsh-threads-row-tail {
  opacity: 0;
}

/* ---------- chips ---------- */
/* Only the one state that blocks the user earns a filled pill; the rest
   lean on the colour rail they already have. */
.dsh-threads-chip {
  flex: none;
  padding: 0;
  font-size: 10px;
  font-weight: 600;
  letter-spacing: 0.01em;
}

.dsh-threads-chip[data-tone="awaiting"] {
  padding: 1px 6px;
  border-radius: 999px;
  background: color-mix(in srgb, var(--threads-await) 16%, transparent);
  color: var(--threads-await);
}

.dsh-threads-chip[data-tone="running"] {
  color: var(--threads-accent);
}

.dsh-threads-chip[data-tone="done"] {
  color: var(--threads-done);
}

/* ---------- tools ---------- */
.dsh-threads-tool {
  display: inline-flex;
  flex: none;
  align-items: center;
  justify-content: center;
  width: 24px;
  height: 24px;
  border: 0;
  border-radius: 5px;
  background: none;
  color: var(--threads-muted);
  cursor: pointer;
  transition: background-color 120ms ease, color 120ms ease;
}

.dsh-threads-tool:hover {
  background: var(--threads-active);
  color: var(--threads-ink);
}

.dsh-threads-tool:focus-visible {
  outline: 2px solid var(--threads-accent);
  outline-offset: 0;
}

.dsh-threads-group-add {
  opacity: 0;
}

.dsh-threads-group-head:hover .dsh-threads-group-add,
.dsh-threads-group-add:focus-visible {
  opacity: 1;
}

/* ---------- show more ---------- */
.dsh-threads-more {
  display: block;
  width: 100%;
  margin: 0 0 4px;
  padding: 4px 8px;
  border: 0;
  border-radius: var(--threads-radius);
  background: none;
  color: var(--threads-muted);
  font: 500 11px/1.4 inherit;
  text-align: start;
  cursor: pointer;
}

.dsh-threads-more:hover {
  background: var(--threads-hover);
  color: var(--threads-ink);
}

/* ---------- empty + loading ---------- */
.dsh-threads-empty {
  display: flex;
  flex-direction: column;
  align-items: center;
  gap: 4px;
  margin: 14px 6px;
  padding: 20px 14px;
  border: 1px dashed var(--threads-line);
  border-radius: 10px;
  color: var(--threads-muted);
  text-align: center;
}

.dsh-threads-empty svg {
  margin-bottom: 2px;
  opacity: 0.7;
}

.dsh-threads-empty strong {
  color: var(--threads-ink);
  font-size: 12.5px;
  font-weight: 600;
}

.dsh-threads-empty span {
  font-size: 11.5px;
  line-height: 1.45;
}

.dsh-threads-empty-action {
  display: inline-flex;
  align-items: center;
  gap: 4px;
  margin-top: 6px;
  border: 1px solid var(--threads-line);
  border-radius: var(--threads-radius);
  padding: 4px 9px;
  background: none;
  color: var(--threads-ink);
  font: 500 11.5px/1.4 inherit;
  cursor: pointer;
}

.dsh-threads-empty-action:hover {
  border-color: var(--threads-accent);
  color: var(--threads-accent);
}

.dsh-threads-skeleton {
  height: 34px;
  margin: 3px 0;
  border-radius: var(--threads-radius);
  background: linear-gradient(
    90deg,
    var(--threads-hover) 25%,
    var(--threads-active) 37%,
    var(--threads-hover) 63%
  );
  background-size: 400% 100%;
  animation: dsh-threads-shimmer 1.4s ease infinite;
}

@keyframes dsh-threads-shimmer {
  from {
    background-position: 100% 0;
  }
  to {
    background-position: 0 0;
  }
}

/* ---------- footer ---------- */
.dsh-threads-footer {
  display: flex;
  flex: none;
  align-items: center;
  justify-content: space-between;
  gap: 6px;
  min-height: 34px;
  padding: 4px 10px;
  border-top: 1px solid var(--threads-line);
  color: var(--threads-muted);
  font-size: 10.5px;
}

.dsh-threads-footer-count {
  font-variant-numeric: tabular-nums;
  letter-spacing: 0.02em;
}

.dsh-threads-footer-slot {
  display: inline-flex;
  align-items: center;
}

/* ---------- compact rail ---------- */
.dsh-threads-compact {
  display: flex;
  flex: 1 1 auto;
  align-items: flex-start;
  justify-content: center;
  padding: 8px 0;
}

/* ---------- quick switcher ---------- */
.dsh-threads-palette {
  --threads-ink: var(--dsw-alias-label-primary, CanvasText);
  --threads-muted: var(--dsw-alias-label-tertiary, #8a8a94);
  --threads-line: var(--dsw-alias-border-l1, rgba(128, 128, 140, 0.18));
  --threads-hover: var(--dsw-alias-interactive-bg-hover, rgba(128, 128, 140, 0.1));
  --threads-accent: var(--dsw-alias-state-business-primary, #4c8dff);

  width: min(520px, 92vw);
  max-height: min(60vh, 520px);
  border: 1px solid var(--threads-line);
  border-radius: 12px;
  padding: 0;
  overflow: hidden;
  background: var(--dsw-alias-bg-base, Canvas);
  color: var(--threads-ink);
  box-shadow: var(--dsw-elevation-prominent, 0 18px 50px rgba(0, 0, 0, 0.28));
}

.dsh-threads-palette::backdrop {
  background: var(--dsw-alias-bg-mask-1, rgba(0, 0, 0, 0.36));
  backdrop-filter: var(--dsw-menu-backdrop-filter, blur(2px));
}

.dsh-threads-palette-field {
  display: flex;
  align-items: center;
  gap: 8px;
  padding: 10px 12px;
  border-bottom: 1px solid var(--threads-line);
  color: var(--threads-muted);
}

.dsh-threads-palette-field input {
  flex: 1 1 auto;
  min-width: 0;
  border: 0;
  background: none;
  color: var(--threads-ink);
  font: 400 15px/1.4 inherit;
  outline: none;
}

.dsh-threads-palette-list {
  display: flex;
  flex-direction: column;
  gap: 1px;
  margin: 0;
  padding: 6px;
  max-height: calc(60vh - 52px);
  overflow-y: auto;
  list-style: none;
}

.dsh-threads-palette-row {
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: 12px;
  width: 100%;
  border: 0;
  border-radius: 6px;
  padding: 8px 10px;
  background: none;
  color: inherit;
  font: inherit;
  text-align: start;
  cursor: pointer;
}

.dsh-threads-palette-row[data-current="true"] {
  background: var(--threads-hover);
}

.dsh-threads-palette-title {
  min-width: 0;
  overflow: hidden;
  font-size: 13px;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.dsh-threads-palette-hint {
  flex: none;
  color: var(--threads-muted);
  font-size: 11px;
}

.dsh-threads-palette-empty {
  margin: 0;
  padding: 18px 14px;
  color: var(--threads-muted);
  font-size: 12.5px;
}

/* Minimal shell: identity, filter, threads and settings only. The stock New
   Session row and the global panel launcher (Plugins, Automation tasks, More)
   are redundant next to the per-workspace +, \`n\` and the new-session shortcut;
   the logo itself still starts a blank session. Hidden only while this sidebar
   is active, so removing the plugin restores the stock chrome. */
[data-slot="sidebar"] [class*="newSessionRow"],
[data-slot="sidebar"] nav[aria-label="Global panels"] {
  display: none;
}

@media (prefers-reduced-motion: reduce) {
  .dsh-threads-rail,
  .dsh-threads-chevron,
  .dsh-threads-search,
  .dsh-threads-tool {
    transition: none;
  }

  .dsh-threads-row[data-state="running"] .dsh-threads-rail,
  .dsh-threads-skeleton {
    animation: none;
  }
}
`;var De="amirreza-ui-sidebar-left",le="amirreza-sidebar.collapsed",Q={kind:"amirreza-ui-sidebar-left.view",value:{}},de=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}],Ee={search:"M7 12.5a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11zM10.8 10.8 14 14",plus:"M8 3.5v9M3.5 8h9",chevron:"m5.5 6.5 2.5 2.5 2.5-2.5",pin:"M6 2.5h4l-.6 3.4 2.1 2.1H4.5l2.1-2.1zM8 8v5.5",archive:"M2.5 3h11v2.5h-11zM3.5 5.5v7h9v-7M6 8.5h4",branch:"M4.5 4.5v5m5-3.5v1a3 3 0 0 1-3 3h-2M4.5 4.5a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm0 8a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3zm5-8a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",panel:"M2.5 3.5h11v9h-11zM6.5 3.5v9",settings:"M2.5 5.5h5M10.5 5.5h3M2.5 10.5h3M8.5 10.5h5M9 4a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M7 9a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3",inbox:"M2.5 8.5h3l1 1.5h3l1-1.5h3M3.2 8.5 5 3.5h6l1.8 5v4h-9.6z",close:"m4.5 4.5 7 7M11.5 4.5l-7 7"};function We(){try{let a=window.localStorage.getItem(le),e=a===null?[]:JSON.parse(a);return new Set(Array.isArray(e)?e.filter(r=>typeof r=="string"):[])}catch{return new Set}}function Oe(a){try{window.localStorage.setItem(le,JSON.stringify([...a]))}catch{}}window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(a){let e=a("react"),{createPortal:r}=a("react-dom");function o({name:s,size:p=16,className:g}){return e.createElement("svg",{"aria-hidden":"true",width:p,height:p,viewBox:"0 0 16 16",fill:"none",stroke:"currentColor",strokeWidth:"1.4",strokeLinecap:"round",strokeLinejoin:"round",className:g},e.createElement("path",{d:Ee[s]}))}let k=null,S=new Set,u=()=>k;function W(s){return S.add(s),()=>{S.delete(s)}}function B(s){k=s;for(let p of S)p()}function c({t:s,openSettings:p,settingsOpen:g,settingsShortcut:b}){let A=e.useSyncExternalStore(W,u),z=s("trigger");return A?r(e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":z,title:z,"aria-haspopup":"dialog","aria-expanded":g,"aria-keyshortcuts":b?.aria,onClick:()=>p()},e.createElement(o,{name:"settings"})),A):null}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(s){let{Dialog:p}=s.coreUi,g="workspace",b=!1,A=!1,z,F=new Set,he=n=>de.some(({id:i})=>i===n);s.inject(["configForms"],n=>{z=n.configForms.get(De);let i=()=>{if(A)return;let h=z?.getSnapshot();if(h?.status!=="ready"||h.value===void 0)return;let C=!1;if(he(h.value.view)&&h.value.view!==g&&(g=h.value.view,C=!0),typeof h.value.showArchived=="boolean"&&h.value.showArchived!==b&&(b=h.value.showArchived,C=!0),C)for(let y of F)y()};s.effect(()=>{i();let h=z?.subscribe(i);return()=>h?.()},"Threads: saved view")}),s.effect(()=>s.contextMenus.register({id:Q.kind,target:Q.kind,order:0,resolve:()=>[...de.map(({id:n,label:i})=>({id:n,label:g===n?i+" (current)":i,disabled:g===n,run(){g=n,A=!0;for(let h of F)h();z?.set("view",n).catch(()=>{})}})),{id:"archived",label:b?"Hide archived":"Show archived",disabled:!1,run(){b=!b,A=!0;for(let n of F)n();z?.set("showArchived",b).catch(()=>{})}}]}),"Threads: view options");function ce(n){let{session:i,project:h,isActive:C,pinned:y,archived:L,status:I,now:m}=n,N=!L&&n.useSessionAccess(i.id,y?"workspace/unpinSession":"workspace/pinSession"),j=n.useSessionAccess(i.id,L?"workspace/unarchiveSession":"workspace/archiveSession"),x=K(i,I),D=_(i),M=i.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),f=[e.createElement("span",{className:"dsh-threads-project",key:"p"},h)];D?(f.push(e.createElement("span",{className:"dsh-threads-dot",key:"d1","aria-hidden":"true"},"\xB7")),f.push(e.createElement("span",{className:"dsh-threads-branch",key:"b",title:D},e.createElement(o,{name:"branch",size:11}),D))):M&&M!==h&&(f.push(e.createElement("span",{className:"dsh-threads-dot",key:"d2","aria-hidden":"true"},"\xB7")),f.push(e.createElement("span",{key:"f",title:i.cwd},M))),f.push(e.createElement("span",{className:"dsh-threads-dot",key:"d3","aria-hidden":"true"},"\xB7")),f.push(e.createElement("time",{key:"t",dateTime:new Date(i.updatedAt).toISOString()},ne(i.updatedAt,m)));let d={kind:"session",value:{sessionId:i.id,displayTitle:i.displayTitle||"New thread"}},w=n.getTriggerProps(d),E=i.displayTitle||"New thread";return e.createElement("li",{className:"dsh-threads-row","data-thread-row":!0,"data-id":i.id,"data-state":x?.tone??"idle","data-active":C?"true":"false"},e.createElement("button",{type:"button",className:"dsh-threads-row-main","aria-current":C?"page":void 0,...w,onClick:()=>n.onOpen(i),title:E},e.createElement("span",{className:"dsh-threads-rail","aria-hidden":"true"}),e.createElement("span",{className:"dsh-threads-row-text"},e.createElement("span",{className:"dsh-threads-row-title"},E),e.createElement("span",{className:"dsh-threads-row-meta"},f)),e.createElement("span",{className:"dsh-threads-row-tail"},x?e.createElement("span",{className:"dsh-threads-chip","data-tone":x.tone},x.label):y&&e.createElement(o,{name:"pin",size:12,className:"dsh-threads-pinned"}))),e.createElement("span",{className:"dsh-threads-row-actions"},N&&e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":(y?"Unpin ":"Pin ")+E,title:y?"Unpin":"Pin",onClick:()=>n.onTogglePin(i,y)},e.createElement(o,{name:"pin",size:13})),j&&e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":(L?"Unarchive ":"Archive ")+E,title:L?"Unarchive":"Archive",onClick:()=>n.onArchive(i,L)},e.createElement(o,{name:"archive",size:13}))))}function pe({open:n,sessions:i,statuses:h,pinned:C,onClose:y,onOpen:L}){let I=e.useRef(null),[m,N]=e.useState(""),[j,x]=e.useState(0),D=m.trim().toLowerCase().split(/\s+/u).filter(Boolean),M=e.useMemo(()=>i.filter(d=>{let w=(d.displayTitle+" "+(d.cwd??"")+" "+(_(d)??"")).toLowerCase();return D.every(E=>w.includes(E))}),[i,m]);if(e.useEffect(()=>{x(0)},[m]),!n)return null;let f=d=>{d!==void 0&&(L(d),y())};return e.createElement(p,{className:"dsh-threads-palette",onDismiss:y,initialFocusRef:I,"aria-label":"Switch to thread"},e.createElement("div",{className:"dsh-threads-palette-field"},e.createElement(o,{name:"search"}),e.createElement("input",{ref:I,value:m,onChange:d=>N(d.currentTarget.value),placeholder:"Switch to thread","aria-label":"Switch to thread",onKeyDown:d=>{d.key==="ArrowDown"?(d.preventDefault(),x(w=>Math.min(w+1,M.length-1))):d.key==="ArrowUp"?(d.preventDefault(),x(w=>Math.max(w-1,0))):d.key==="Enter"&&(d.preventDefault(),f(M[j]))}}),e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":"Close",onClick:y},e.createElement(o,{name:"close",size:14}))),M.length===0?e.createElement("p",{className:"dsh-threads-palette-empty"},"No thread matches this filter."):e.createElement("ul",{className:"dsh-threads-palette-list"},M.map((d,w)=>e.createElement("li",{key:d.id},e.createElement("button",{type:"button",className:"dsh-threads-palette-row","data-current":w===j?"true":"false",onMouseEnter:()=>x(w),onClick:()=>f(d)},e.createElement("span",{className:"dsh-threads-palette-title"},d.displayTitle||"New thread"),e.createElement("span",{className:"dsh-threads-palette-hint"},_(d)??d.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)))))))}function ue(n){let{wide:i,useContextMenu:h,useSessionAccess:C,useWorkspaceAccess:y,useRemoteAccess:L}=n,I=n.useSessions(t=>t),m=n.useSessionStatus(t=>t),N=n.useWorkspaces(t=>t),j=n.usePanelInfo(t=>t.activePanelId),x=L("session/create"),{getTriggerProps:D}=h(),M=D(Q),[f,d]=e.useState(""),[w,E]=e.useState(g),[H,me]=e.useState(b),[we,ve]=e.useState(We),[be,ye]=e.useState({}),[xe,J]=e.useState(!1),[ke,Se]=e.useState(()=>Date.now()),X=e.useRef(null),Z=e.useRef(null);e.useEffect(()=>{let t=window.setInterval(()=>Se(Date.now()),6e4);return()=>window.clearInterval(t)},[]),e.useEffect(()=>{let t=()=>{E(g),me(b)};return F.add(t),t(),()=>{F.delete(t)}},[]);let O=N.pinnedSessionIds??[],U=e.useMemo(()=>q(N,I,{query:f,flat:w==="recent",showArchived:H,statuses:m,pinned:O}),[N,I,f,w,H,m,O]),Ne=e.useMemo(()=>q(N,I,{query:"",flat:!0,showArchived:!1,statuses:m,pinned:O}).flatMap(t=>t.sessions),[N,I,m,O]),G=oe(U),R=I.phase==="ready"&&N.phase==="ready",$=f.trim().length>0,Me=e.useMemo(()=>new Set(N.archivedSessionIds),[N.archivedSessionIds]),ee=e.useCallback(t=>{s.uiWorkspace.openSession(t.id)},[]),Te=async(t,T)=>{try{await(T?s.uiWorkspace.unpinSession(t.id):s.uiWorkspace.pinSession(t.id))}catch(l){console.warn("thread pin failed:",l)}},Ae=async(t,T)=>{try{T?await s.uiWorkspace.unarchiveSession(t.id):await s.uiWorkspace.archiveSession(t.id)}catch{let l=t.displayTitle||"this thread";window.confirm("Stop running work and archive "+l+"?")&&await s.uiWorkspace.archiveSession(t.id,{stopActivity:!0}).catch(v=>{console.warn("thread archive failed:",v)})}},Ce=t=>{ve(T=>{let l=new Set(T);return l.has(t)?l.delete(t):l.add(t),Oe(l),l})},Ie=t=>{if(t.target.closest("input"))return;let l=Array.from(X.current?.querySelectorAll(".dsh-threads-row-main")??[]);if(l.length===0)return;let v=l.findIndex(P=>P===document.activeElement||P.contains(document.activeElement));t.key==="ArrowDown"?(t.preventDefault(),l[Math.min(v+1,l.length-1)]?.focus()):t.key==="ArrowUp"?(t.preventDefault(),l[Math.max(v-1,0)]?.focus()):t.key==="Home"?(t.preventDefault(),l[0]?.focus()):t.key==="End"?(t.preventDefault(),l.at(-1)?.focus()):t.key==="/"?(t.preventDefault(),Z.current?.focus()):t.key.toLowerCase()==="n"&&!t.metaKey&&!t.ctrlKey&&!t.altKey&&(t.preventDefault(),x&&s.uiWorkspace.startSession())},Pe={...M,onKeyDown:t=>{if((t.metaKey||t.ctrlKey)&&t.key.toLowerCase()==="k"){t.preventDefault(),J(!0);return}M.onKeyDown?.(t),Ie(t)},onContextMenu:t=>{t.target instanceof HTMLInputElement||M.onContextMenu?.(t)}};if(!i)return e.createElement("div",{className:"dsh-threads-compact"},e.createElement("style",null,Y),e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":"Expand sidebar",title:"Expand sidebar",onClick:()=>s.layout.toggleSidebar()},e.createElement(o,{name:"panel"})));let te=(t,T,l)=>e.createElement("ul",{className:l?"dsh-threads-list dsh-threads-list-nested":"dsh-threads-list"},t.map(v=>e.createElement(ce,{key:v.id,session:v,project:T,isActive:j===null&&!!v.retainedBy.mainView,pinned:O.includes(v.id),archived:Me.has(v.id),status:m.get(v.id),now:ke,useSessionAccess:C,getTriggerProps:D,onTogglePin:(P,V)=>{Te(P,V)},onArchive:(P,V)=>{Ae(P,V)},onOpen:ee})));return e.createElement("div",{className:"dsh-threads-frame"},e.createElement("nav",{className:"dsh-threads","aria-label":"Threads",...Pe},e.createElement("style",null,Y),e.createElement("div",{className:"dsh-threads-search"},e.createElement(o,{name:"search",className:"dsh-threads-search-icon",size:14}),e.createElement("input",{ref:Z,className:"dsh-threads-search-input","aria-label":"Filter threads",placeholder:"Filter threads",value:f,onChange:t=>d(t.currentTarget.value),onKeyDown:t=>{t.key==="Escape"&&d("")}}),e.createElement("kbd",{className:"dsh-threads-kbd","aria-hidden":"true"},"\u2318K")),e.createElement("div",{className:"dsh-threads-body",ref:X},R?G===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement(o,{name:"inbox",size:22}),e.createElement("strong",null,$?"No matching threads":H?"No archived threads":"No threads yet"),e.createElement("span",null,$?"Try a title, project or branch name.":H?"Archived threads appear here.":"Start a thread and it will show up here."),!$&&!H&&x&&e.createElement("button",{type:"button",className:"dsh-threads-empty-action",onClick:()=>s.uiWorkspace.startSession()},e.createElement(o,{name:"plus",size:13})," New thread")):w==="recent"?e.createElement(e.Fragment,null,e.createElement("div",{className:"dsh-threads-section"},e.createElement("h2",null,"Recently updated"),x&&e.createElement("button",{type:"button",className:"dsh-threads-tool","aria-label":"New thread",title:"New thread",onClick:()=>s.uiWorkspace.startSession()},e.createElement(o,{name:"plus",size:14}))),te(U[0]?.sessions??[],"",!1)):U.map(t=>{let T=we.has(t.id),l=re(t.sessions,{statuses:m,pinned:O}),v=be[t.id]??6,P=ie(t.sessions,v);return e.createElement("section",{className:"dsh-threads-group",key:t.id,"data-collapsed":T?"true":"false"},e.createElement("div",{className:"dsh-threads-group-head"},e.createElement("button",{type:"button",className:"dsh-threads-group-toggle","aria-expanded":!T,onClick:()=>Ce(t.id)},e.createElement(o,{name:"chevron",className:"dsh-threads-chevron",size:12}),e.createElement("span",{className:"dsh-threads-group-name",title:t.path??t.title},t.title)),e.createElement("span",{className:"dsh-threads-group-state","aria-label":ge(l)},l.attention&&e.createElement("span",{className:"dsh-threads-state-dot","data-tone":l.attention.tone}),e.createElement("span",{className:"dsh-threads-group-count","data-tone":l.attention?.tone},t.sessions.length)),t.workspaceId!==void 0&&e.createElement(fe,{workspaceId:t.workspaceId,useWorkspaceAccess:y})),!T&&e.createElement(e.Fragment,null,te(P.visible,t.title,!0),P.hidden>0&&e.createElement("button",{type:"button",className:"dsh-threads-more",onClick:()=>ye(V=>({...V,[t.id]:v+8}))},"Show ",Math.min(P.hidden,8)," more")))}):e.createElement("ul",{className:"dsh-threads-list","aria-hidden":"true"},[0,1,2,3].map(t=>e.createElement("li",{className:"dsh-threads-skeleton",key:t})))),e.createElement("footer",{className:"dsh-threads-footer"},e.createElement("span",{className:"dsh-threads-footer-count"},R?G+" "+(G===1?"thread":"threads"):""),e.createElement("span",{ref:B,className:"dsh-threads-footer-slot"}))),e.createElement(pe,{open:xe,sessions:Ne,statuses:m,pinned:O,onClose:()=>J(!1),onOpen:ee}))}function ge(n){return n.awaiting>0?n.awaiting+" awaiting you":n.running>0?n.running+" running":n.unread>0?n.unread+" finished":"idle"}function fe({workspaceId:n,useWorkspaceAccess:i}){return i(n,"session/create")?e.createElement("button",{type:"button",className:"dsh-threads-tool dsh-threads-group-add","aria-label":"New thread in this workspace",title:"New thread",onClick:()=>s.uiWorkspace.startSession(n)},e.createElement(o,{name:"plus",size:14})):null}s.slots.inject("sidebar.workspaces",()=>s.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},ue)),s.slots.inject("settings.launcher",()=>s.slots.register({name:"settings.launcher",id:"amirreza-ui-sidebar-left",priority:-1,locale:"settings"},c))}}}});})();
