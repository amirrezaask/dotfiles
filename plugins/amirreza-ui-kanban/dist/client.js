"use strict";(()=>{var R=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],F="amirreza-kanban.project";function Ce(r,e,s){return s?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&r.running===!0?"running":"idle"}function ee(r,e,s,c,o){let a=new Set(c),u=Ie(o),V=[];for(let m of r.sessionIds){let l=e.byId[m];if(l===void 0||l.origin==="subagent"||l.blank&&(l.retainedBy.mainView??0)===0)continue;let T=`${r.title} ${l.displayTitle} ${l.cwd??""}`.toLowerCase();if(!u.every(O=>T.includes(O)))continue;let B=s.get(m),W=a.has(m);V.push({session:l,status:B,column:Ce(l,B,W),archived:W})}let K=new Map(R.map(({id:m})=>[m,[]]));for(let m of V)K.get(m.column)?.push(m);return R.map(m=>({...m,cards:(K.get(m.id)??[]).sort((l,T)=>T.session.updatedAt-l.session.updatedAt)}))}function ne(r,e){return r.sessionIds.reduce((s,c)=>{let o=e.byId[c];return o===void 0||o.origin==="subagent"||o.blank&&(o.retainedBy.mainView??0)===0?s:s+1},0)}function Ne(r,e){let s=new Set(r.archivedSessionIds);for(let c of e.ids){let o=e.byId[c];if(o===void 0||o.origin==="subagent"||s.has(c)||(o.retainedBy.mainView??0)===0)continue;let a=r.items.find(u=>u.sessionIds.includes(c));if(a!==void 0)return a.workspaceId}}function te(r,e,s){return r.items.length===0||e!==void 0&&r.items.some(c=>c.workspaceId===e)?e:Ne(r,s)??r.items[0]?.workspaceId}function re(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&r.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function ae(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function oe(r,e){let s=Math.max(0,Math.floor((e-r)/6e4));return s<1?"Now":s<60?`${s}m`:s<1440?`${Math.floor(s/60)}h`:`${Math.floor(s/1440)}d`}function U(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],s=e.length>1?e.slice(0,2).map(o=>Array.from(o)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),c=0;for(let o of r)c=(c*31+(o.codePointAt(0)??0))%4;return{initials:s.toUpperCase(),tone:c}}function ie(){try{return globalThis.localStorage?.getItem(F)??void 0}catch{return}}function $(r){try{r===void 0?globalThis.localStorage?.removeItem(F):globalThis.localStorage?.setItem(F,r)}catch{}}function Ie(r){return r.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var se=`:root {
  --ak-border: var(--dsw-alias-border-l1, #e4e4e7);
  --ak-muted: var(--dsw-alias-label-secondary, #71717a);
  --ak-hover: var(--dsw-alias-interactive-bg-hover, rgb(0 0 0 / 5%));
}

.ak-root {
  display: flex;
  flex-direction: column;
  width: 100%;
  height: 100%;
  min-width: 0;
  min-height: 0;
  overflow: hidden;
  padding-top: var(--dsh-frame-top-clearance, 0px);
  background: var(--dsw-alias-bg-base, Canvas);
  color: var(--dsw-alias-label-primary, CanvasText);
  font-size: 13px;
  line-height: 1.45;
}

.ak-toolbar {
  display: flex;
  flex: none;
  align-items: center;
  gap: 12px;
  min-height: 56px;
  padding: 8px 16px;
  border-bottom: 1px solid var(--ak-border);
  background: var(--dsw-alias-bg-base, Canvas);
}

.ak-project {
  position: relative;
  display: flex;
  align-items: center;
  min-width: 0;
}

.ak-project-trigger-wrap {
  display: inline-flex;
  min-width: 0;
}

.dsh-core-ui-button.ak-project-trigger {
  max-width: min(320px, 40vw);
  min-height: 32px;
  height: 32px;
  gap: 8px;
  padding: 0 10px;
  border-radius: 8px;
  font-size: 13px;
  font-weight: 500;
}

.ak-project-name {
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.ak-project-trigger .ak-icon {
  flex: none;
  color: var(--ak-muted);
}

.ak-project-menu {
  position: absolute;
  inset-block-start: calc(100% + 6px);
  inset-inline-start: 0;
  z-index: 40;
  width: min(320px, calc(100vw - 32px));
  max-height: min(420px, 60vh);
  overflow: auto;
  padding: 6px;
  border: 1px solid var(--ak-border);
  border-radius: var(--dsw-radius-lg, 12px);
  background: var(--dsw-specific-menu, var(--dsw-alias-bg-overlay, Canvas));
  box-shadow: var(--dsw-elevation-prominent, 0 12px 40px rgb(0 0 0 / 18%));
  scrollbar-width: thin;
}

.ak-project-option {
  display: flex;
  align-items: center;
  gap: 8px;
  width: 100%;
  min-height: 34px;
  border: 0;
  border-radius: 8px;
  padding: 4px 8px;
  background: transparent;
  color: inherit;
  font: inherit;
  text-align: start;
  cursor: pointer;
}

.ak-project-option:hover,
.ak-project-option[aria-checked="true"] {
  background: var(--ak-hover);
}

.ak-project-option[aria-checked="true"] {
  font-weight: 500;
}

.ak-project-option:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary, #6283b1);
  outline-offset: -2px;
}

.ak-project-option-name {
  flex: 1;
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.ak-project-check {
  display: inline-flex;
  flex: none;
  width: 16px;
  justify-content: center;
  color: var(--dsw-alias-state-business-primary, #6283b1);
}

.ak-project-check .ak-icon {
  width: 14px;
  height: 14px;
}

.ak-project-option-count {
  color: var(--ak-muted);
  font-size: 11px;
  font-variant-numeric: tabular-nums;
}

.ak-project-menu-empty {
  margin: 4px;
  color: var(--ak-muted);
  font-size: 12px;
}

.ak-search {
  display: flex;
  flex: 0 1 280px;
  min-width: 160px;
}

.ak-search .dsh-core-ui-search > input {
  min-height: 30px;
  font-size: 12px;
}

.ak-toolbar-spacer {
  flex: 1;
}

.dsh-core-ui-button.ak-toolbar-button {
  flex: none;
  min-height: 32px;
  height: 32px;
  gap: 6px;
  padding: 0 10px;
  border-radius: 8px;
  color: var(--ak-muted);
  font-size: 12px;
}

.dsh-core-ui-button.ak-toolbar-button:hover {
  color: var(--dsw-alias-label-primary, CanvasText);
}

.ak-toolbar-button-label {
  white-space: nowrap;
}

.dsh-core-ui-button.ak-board-launcher {
  min-height: 26px;
  height: 26px;
  gap: 5px;
  padding: 0 8px;
  border-radius: 7px;
  color: var(--ak-muted);
  font-size: 12px;
}

.dsh-core-ui-button.ak-board-launcher:hover {
  color: inherit;
}

.ak-board {
  display: grid;
  grid-template-columns: repeat(4, minmax(260px, 1fr));
  grid-auto-rows: minmax(0, 1fr);
  align-items: stretch;
  gap: 14px;
  flex: 1;
  min-height: 0;
  overflow: auto;
  padding: 16px;
  scrollbar-width: thin;
}

.ak-column {
  display: flex;
  flex-direction: column;
  min-width: 0;
  min-height: 0;
  overflow: hidden;
  border: 1px solid var(--ak-border);
  border-radius: 14px;
  background: var(--dsw-alias-bg-layer-1, color-mix(in srgb, Canvas 4%, transparent));
}

.ak-column-header {
  display: flex;
  flex: none;
  align-items: center;
  justify-content: space-between;
  gap: 8px;
  min-height: 44px;
  padding: 10px 14px 8px;
}

.ak-column-name {
  display: flex;
  align-items: center;
  gap: 8px;
  font-size: 12px;
  font-weight: 600;
  letter-spacing: 0.01em;
}

.ak-column-dot {
  width: 8px;
  height: 8px;
  border-radius: 50%;
  background: var(--ak-muted);
}

.ak-column-dot[data-column="input"] {
  background: var(--dsw-alias-state-warn-primary, #df9a3d);
}

.ak-column-dot[data-column="running"] {
  background: var(--dsw-alias-brand-primary, #6d96dc);
}

.ak-column-dot[data-column="idle"] {
  background: var(--dsw-alias-state-idle-primary, #8a8a93);
}

.ak-column-dot[data-column="archived"] {
  background: var(--ak-muted);
}

.ak-column-count {
  color: var(--ak-muted);
  font-size: 11px;
  font-variant-numeric: tabular-nums;
}

.ak-column-cards {
  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  gap: 8px;
  min-height: 0;
  overflow-y: auto;
  padding: 0 10px 12px;
  scrollbar-width: thin;
}

.ak-root .ak-card {
  align-content: start;
  gap: 3px;
  min-height: 74px;
  border: 1px solid var(--ak-border);
  border-radius: 10px;
  padding: 9px 10px;
  background: var(--dsw-alias-bg-base, Canvas);
}

.ak-root .ak-card:hover {
  background: var(--ak-hover);
}

.ak-root .ak-card[data-active="true"] {
  border-color: var(--dsw-alias-brand-primary, #6d96dc);
}

.ak-root .ak-card:disabled {
  cursor: default;
  opacity: 0.68;
}

.ak-root .ak-card:disabled:hover {
  background: var(--dsw-alias-bg-base, Canvas);
}

.ak-root .ak-card .dsh-core-ui-thread-title {
  display: -webkit-box;
  overflow: hidden;
  white-space: normal;
  -webkit-box-orient: vertical;
  -webkit-line-clamp: 2;
}

.ak-root .ak-card .dsh-core-ui-thread-meta {
  min-width: 0;
}

.ak-column-empty {
  margin: 0;
  border: 1px dashed var(--ak-border);
  border-radius: 9px;
  padding: 14px 10px;
  color: var(--ak-muted);
  font-size: 12px;
  text-align: center;
}

.ak-notice {
  display: flex;
  flex: none;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  margin: 12px 16px 0;
  padding: 8px 10px;
  border: 1px solid color-mix(in srgb, var(--dsw-alias-state-warn-primary, #df9a3d) 45%, transparent);
  border-radius: 9px;
  background: color-mix(in srgb, var(--dsw-alias-state-warn-primary, #df9a3d) 10%, transparent);
  color: var(--dsw-alias-label-primary, CanvasText);
  font-size: 12px;
}

.ak-state {
  display: flex;
  flex: 1;
  flex-direction: column;
  align-items: center;
  justify-content: center;
  gap: 6px;
  padding: 32px;
  color: var(--ak-muted);
  font-size: 13px;
  text-align: center;
}

.ak-state strong {
  color: var(--dsw-alias-label-primary, CanvasText);
  font-size: 14px;
  font-weight: 500;
}

.ak-drawer-backdrop {
  position: fixed;
  inset: 0;
  z-index: 59;
  background: color-mix(in srgb, var(--dsw-alias-bg-base, #000) 28%, transparent);
  backdrop-filter: blur(1px);
}

.ak-drawer {
  position: fixed;
  inset-block: 0;
  inset-inline: auto 0;
  z-index: 60;
  display: flex;
  flex-direction: column;
  width: min(760px, 96vw);
  height: 100dvh;
  max-height: 100dvh;
  margin: 0;
  padding: 0;
  overflow: hidden;
  border: 0;
  border-inline-start: 1px solid var(--ak-border);
  border-radius: 16px 0 0 16px;
  background: var(--dsw-alias-bg-base, Canvas);
  color: var(--dsw-alias-label-primary, CanvasText);
  box-shadow: var(--dsw-elevation-prominent, -18px 0 50px rgb(0 0 0 / 18%));
  outline: none;
}

.ak-drawer-header {
  display: flex;
  flex: none;
  align-items: flex-start;
  justify-content: space-between;
  gap: 12px;
  padding: max(12px, var(--dsh-frame-top-clearance, 0px)) 16px 12px;
  border-bottom: 1px solid var(--ak-border);
}

.ak-drawer-heading {
  display: flex;
  flex-direction: column;
  gap: 2px;
  min-width: 0;
}

.ak-drawer-eyebrow {
  overflow: hidden;
  color: var(--ak-muted);
  font-size: 11px;
  font-weight: 600;
  letter-spacing: 0.04em;
  text-overflow: ellipsis;
  text-transform: uppercase;
  white-space: nowrap;
}

.ak-drawer-title {
  margin: 0;
  overflow: hidden;
  font-size: 16px;
  font-weight: 600;
  line-height: 1.3;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.ak-drawer-actions {
  display: flex;
  flex: none;
  align-items: center;
  gap: 4px;
}

.ak-drawer-close {
  flex: none;
}

.ak-drawer-body {
  display: flex;
  flex: 1;
  flex-direction: column;
  width: 100%;
  min-height: 0;
}

@media (max-width: 1200px) {
  .ak-board {
    grid-template-columns: repeat(4, minmax(220px, 1fr));
  }
}

@media (max-width: 1000px) {
  .ak-board {
    grid-template-columns: repeat(4, minmax(200px, 1fr));
  }
}

@media (max-width: 900px) {
  .ak-search {
    flex-basis: 200px;
  }
}

@media (max-width: 767px) {
  .ak-drawer {
    width: 100vw;
    border-inline-start: 0;
    border-radius: 0;
  }
}

@media (max-width: 720px) {
  .ak-toolbar {
    flex-wrap: wrap;
  }

  .ak-search {
    order: 3;
    flex: 1 1 100%;
  }

  .ak-toolbar-button-label {
    display: none;
  }

  .ak-board {
    grid-template-columns: repeat(4, minmax(240px, 1fr));
    padding: 12px;
  }
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(r){let e=r("react"),{createPortal:s}=r("react-dom"),c={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",chevron:"m6 8 4 4 4-4",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",expand:"M3 8V3h5 M12 3h5v5 M17 12v5h-5 M8 17H3v-5",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",panel:"M3 4h14v12H3z M8 4v12"};function o({name:a,size:u=16}){return e.createElement("svg",{"aria-hidden":"true",width:u,height:u,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:c[a]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(a){let{Button:u,SearchInput:V,SidebarThreadCard:K}=a.coreUi,m;a.inject(["uiAnimations"],t=>{m=f=>t.uiAnimations.play("drawer",f)});let l,T,B=null,W={reference:void 0,sessionId:void 0},O=new Set,Q={getSnapshot:()=>W,subscribe(t){return O.add(t),()=>{O.delete(t)}}};function J(){W={reference:l,sessionId:T};for(let t of O)t()}function q(){let t=B,f=l;B=null,l=void 0,T=void 0,J(),window.requestAnimationFrame(()=>{t?.isConnected&&t.focus(),f?.release()})}function de(t){if(T===t)return!0;let f=document.activeElement;B=f instanceof HTMLElement?f:null;let y;try{y=a.sessions.retain(t,{source:"kanban"})}catch(k){return console.error("[amirreza-ui-kanban] could not open the thread",k),!1}y.ready.catch(k=>{console.error("[amirreza-ui-kanban] opening the thread failed",k)});let z=l;return l=y,T=t,J(),z!==void 0&&window.requestAnimationFrame(()=>z.release()),!0}function le(t){return e.createElement(e.Fragment,null,t.renderSlot("conversation.session",{view:"chat"}))}function ce({renderFactorySlot:t,useSession:f,useConversation:y,useSessions:z,sessionId:k}){let h=f(P=>P),g=y(P=>P),N=z(P=>P.byId[k]?.blank),d=h?.blank??!0,L=h?.awaitingFirstTurn??!1,p=h?.running??!1,S=h?.promptAttempted??!1,v=h?.openState??"loading",b=(g?.activeTargets.size??0)>0||!d&&!L||p?"active":S?"engaging":"blank",M=b==="blank"&&v==="loading"&&N!==!0,D=b==="blank"&&(v==="open"||N===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},t("conversation.content",{variant:"embedded",phase:M?"settling":D?"hero":"active",hero:D},{slots:{views:le}}))}function ue({title:t,subtitle:f,running:y,openInChat:z,close:k,children:h}){let g=e.useRef(null),N=e.useRef(y);return N.current=y,e.useLayoutEffect(()=>{let d=g.current;if(d===null)return;d.focus({preventScroll:!0}),m?.(d);let L=p=>{if(p.key==="Tab"){let v=[...d.querySelectorAll('a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])')].filter(M=>M.offsetParent!==null||M===document.activeElement);if(v.length===0)return;let w=v[0],b=v[v.length-1];if(document.activeElement===d){p.preventDefault(),(p.shiftKey?b:w)?.focus();return}!p.shiftKey&&document.activeElement===b?(p.preventDefault(),w?.focus()):p.shiftKey&&document.activeElement===w&&(p.preventDefault(),b?.focus());return}if(p.key!=="Escape"||p.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let S=d.querySelector("[data-conversation-content]");N.current&&S?.contains(document.activeElement)===!0||(p.preventDefault(),k())};return document.addEventListener("keydown",L),()=>{document.removeEventListener("keydown",L)}},[k]),e.createElement(e.Fragment,null,e.createElement("div",{className:"ak-drawer-backdrop","aria-hidden":"true",onClick:k}),e.createElement("div",{ref:g,className:"ak-drawer",role:"dialog","aria-modal":"true","aria-label":t,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},f),e.createElement("h2",{className:"ak-drawer-title"},t)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(u,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Open thread in the full chat",title:"Open in full chat",onClick:z},e.createElement(o,{name:"expand"})),e.createElement(u,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:k},e.createElement(o,{name:"close"})))),h))}function pe({renderSlot:t,SessionProvider:f,useSessions:y,useWorkspaces:z,useSessionStatus:k}){let h=y(n=>n),g=z(n=>n),N=k(n=>n),d=e.useSyncExternalStore(Q.subscribe,Q.getSnapshot),[L,p]=e.useState(ie),[S,v]=e.useState(""),[w,b]=e.useState(!1),[M,D]=e.useState(null),[Y,P]=e.useState(()=>Date.now()),A=e.useRef(null),H=e.useRef(null),E=te(g,L,h),C=g.items.find(n=>n.workspaceId===E),he=g.phase==="ready"&&h.phase==="ready",_=U(C?.title??"Projects"),ge=d.sessionId===void 0?!1:N.get(d.sessionId)?.running??!1;e.useEffect(()=>{E===void 0||E===L||(p(E),$(E))},[E,L]),e.useEffect(()=>{let n=window.setInterval(()=>P(Date.now()),6e4);return()=>window.clearInterval(n)},[]),e.useEffect(()=>()=>q(),[]),e.useEffect(()=>{if(!w)return;let n=x=>{let j=x.target;j instanceof Node&&A.current?.contains(j)!==!0&&H.current?.contains(j)!==!0&&b(!1)},i=x=>{x.key==="Escape"&&(x.preventDefault(),x.stopPropagation(),b(!1),H.current?.querySelector("button")?.focus())},I=x=>{let j=x.target;j instanceof Node&&A.current?.contains(j)!==!0&&H.current?.contains(j)!==!0&&b(!1)};return document.addEventListener("pointerdown",n,!0),document.addEventListener("keydown",i,!0),document.addEventListener("focusin",I,!0),()=>{document.removeEventListener("pointerdown",n,!0),document.removeEventListener("keydown",i,!0),document.removeEventListener("focusin",I,!0)}},[w]),e.useEffect(()=>{if(!w)return;(A.current?.querySelector('[aria-checked="true"]')??A.current?.querySelector('[role="menuitemradio"]'))?.focus()},[w]);let G=e.useMemo(()=>C===void 0?[]:ee(C,h,N,g.archivedSessionIds,S),[C,h,N,g.archivedSessionIds,S]),be=d.sessionId===void 0?"":h.byId[d.sessionId]?.displayTitle??"Thread",ke=C?.title??"Project";function ve(n){q(),p(n),$(n),v(""),D(null),b(!1),H.current?.querySelector("button")?.focus()}function we(){d.sessionId!==void 0&&a.uiWorkspace.openSession(d.sessionId)}function xe(n){let i=[...A.current?.querySelectorAll('[role="menuitemradio"]')??[]];if(i.length===0)return;let I=i.indexOf(document.activeElement);n.key==="ArrowDown"?(n.preventDefault(),i[(I+1)%i.length]?.focus()):n.key==="ArrowUp"?(n.preventDefault(),i[(I-1+i.length)%i.length]?.focus()):n.key==="Home"?(n.preventDefault(),i[0]?.focus()):n.key==="End"&&(n.preventDefault(),i[i.length-1]?.focus())}function ye(n){let i=n.session.displayTitle||"Untitled thread",I=re(n.session,n.status),x=ae(n.session),j=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),X=x??j,Se=d.sessionId===n.session.id,Z=new Date(n.session.updatedAt);return e.createElement(K,{key:n.session.id,className:"ak-card",isActive:Se,disabled:n.archived,"aria-label":`${i}${n.archived?" (archived)":""}`,title:i,workspace:C?.title??"Project",badge:_,activity:I===void 0?e.createElement("time",{dateTime:Z.toISOString(),title:Z.toLocaleString()},oe(n.session.updatedAt,Y)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":I.tone},I.label),detail:X===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(o,{name:x===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:x??n.session.cwd},X)),onClick:()=>{n.archived||(de(n.session.id)?D(null):D("Could not open this thread. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-kanban":"",inert:d.reference!==void 0},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-project"},e.createElement("span",{ref:H,className:"ak-project-trigger-wrap"},e.createElement(u,{size:"xs",className:"ak-project-trigger","aria-haspopup":"menu","aria-expanded":w,onClick:()=>b(n=>!n)},e.createElement("span",{className:"dsh-core-ui-thread-mark","data-tone":_.tone,"aria-hidden":"true"},C===void 0?"\u2013":_.initials),e.createElement("span",{className:"ak-project-name"},C?.title??"Projects"),e.createElement(o,{name:"chevron"}))),w&&e.createElement("div",{ref:A,className:"ak-project-menu",role:"menu","aria-label":"Switch project",onKeyDown:xe,onBlur:n=>{let i=n.relatedTarget;i instanceof Node&&(n.currentTarget.contains(i)||H.current?.contains(i)===!0)||b(!1)}},g.items.length===0?e.createElement("p",{className:"ak-project-menu-empty"},"No projects yet"):g.items.map(n=>{let i=U(n.title);return e.createElement("button",{key:n.workspaceId,type:"button",role:"menuitemradio","aria-checked":n.workspaceId===E,className:"ak-project-option",onClick:()=>ve(n.workspaceId)},e.createElement("span",{className:"dsh-core-ui-thread-mark","data-tone":i.tone,"aria-hidden":"true"},i.initials),e.createElement("span",{className:"ak-project-option-name"},n.title),e.createElement("span",{className:"ak-project-check","aria-hidden":"true"},n.workspaceId===E?e.createElement(o,{name:"check"}):null),e.createElement("span",{className:"ak-project-option-count"},ne(n,h)))}))),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(V,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:S,onChange:n=>v(n.currentTarget.value)})),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:()=>{if(d.sessionId!==void 0){a.uiWorkspace.openSession(d.sessionId);return}a.layout.selectPanel(null)}},e.createElement(o,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>a.layout.toggleSidebar()},e.createElement(o,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation"))),M===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,M),e.createElement(u,{size:"xs",onClick:()=>D(null)},"Dismiss")),g.state==="error"?e.createElement("div",{className:"ak-state",role:"alert"},e.createElement("strong",null,"Projects unavailable"),e.createElement("span",null,g.error?.message??"DSH could not load the workspace list. Reconnect and try again.")):he?C===void 0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No projects yet"),e.createElement("span",null,"Open a folder in DSH to create a workspace, then come back.")):S.trim()!==""&&G.every(n=>n.cards.length===0)?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",S.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(u,{size:"xs",className:"ak-toolbar-button",onClick:()=>v("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":`${C.title} board`},G.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"aria-label":n.title},e.createElement("header",{className:"ak-column-header"},e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},S.trim()===""?n.empty:"No matches"):n.cards.map(ye))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026"),d.reference!==void 0&&d.sessionId!==void 0?s(e.createElement(ue,{title:be||"Thread",subtitle:ke,running:ge,openInChat:we,close:q},e.createElement(f,{session:d.reference},t("amirreza-kanban.drawer",{}))),document.body):null)}function me(){return e.createElement(u,{size:"xs",className:"ak-board-launcher","aria-label":"Open kanban board",title:"Open kanban board",onClick:()=>a.layout.selectPanel("kanban")},e.createElement(o,{name:"board"}),e.createElement("span",null,"Board"))}function fe({size:t}){return e.createElement(o,{name:"board",size:t})}a.effect(()=>{let t=document.createElement("style");return t.dataset.dshKanban="",t.textContent=se,document.head.append(t),()=>t.remove()},"kanban: styles"),a.effect(()=>{let t=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&a.layout.toggleSidebar()},0);return()=>{window.clearTimeout(t),q()}},"kanban: main takeover"),a.slots.inject("main",()=>{let t=a.slots.register({name:"main",key:"kanban",children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},pe);try{a.layout.selectPanel("kanban")}catch(f){console.error("[amirreza-ui-kanban] could not select the board",f)}return t}),a.slots.inject("amirreza-kanban.drawer",()=>a.slots.register({name:"amirreza-kanban.drawer"},ce)),a.slots.inject("conversation.header.leading",()=>a.slots.register({name:"conversation.header.leading"},me)),a.slots.inject("sidebar.panellist",()=>a.slots.register({name:"sidebar.panellist",id:"kanban",order:-10,label:"Board"},fe))}}}});})();
