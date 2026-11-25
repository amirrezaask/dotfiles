"use strict";(()=>{var H=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],ee=H.map(({id:t})=>t),Q=360,sn=1100,we=760,ke="amirreza-kanban.columns",ve="amirreza-kanban.drawerWidth";function dn(t,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&t.running===!0?"running":"idle"}function xe(t){let e=new Map;for(let a of t.items)for(let s of a.sessionIds)e.has(s)||e.set(s,a);return e}function ye(t,e){let a=e.get(t.id);return a!==void 0?a.title:t.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function oe(t,e,a){let s=e.byId[a];return s===void 0?"Thread":ye(s,xe(t))}function Se(t,e,a,s){let d=new Set(t.archivedSessionIds),p=xe(t),j=cn(s),X=[];for(let m of e.ids){let f=e.byId[m];if(f===void 0||f.origin==="subagent"||f.blank&&(f.retainedBy.mainView??0)===0)continue;let C=ye(f,p),F=`${C} ${f.displayTitle} ${f.cwd??""}`.toLowerCase();if(!j.every(Y=>F.includes(Y)))continue;let K=a.get(m),A=d.has(m);X.push({session:f,status:K,column:dn(f,K,A),archived:A,project:C})}let _=new Map(H.map(({id:m})=>[m,[]]));for(let m of X)_.get(m.column)?.push(m);return H.map(m=>({...m,cards:(_.get(m.id)??[]).sort((f,C)=>C.session.updatedAt-f.session.updatedAt)}))}function ln(t){if(t===void 0||t.length!==H.length)return!1;let e=new Set(t);return e.size===H.length&&H.every(({id:a})=>e.has(a))}function un(t){return ln(t)?[...t]:[...ee]}function Ce(t,e){let a=new Map(t.map(s=>[s.id,s]));return e.flatMap(s=>{let d=a.get(s);return d===void 0?[]:[d]})}function Ne(t,e,a){let s=t.indexOf(e),d=t.indexOf(a);if(s<0||d<0||s===d)return[...t];let p=[...t];p.splice(s,1);let j=p.indexOf(a);return p.splice(j,0,e),p}function Te(){try{let t=te()?.getItem(ke);if(t==null)return[...ee];let e=JSON.parse(t);return Array.isArray(e)?un(e.filter(a=>typeof a=="string")):[...ee]}catch{return[...ee]}}function ze(t){try{te()?.setItem(ke,JSON.stringify(t))}catch{}}function ne(t){return Math.max(Q,Math.min(sn,t*.96))}function O(t,e){let a=ne(e);return Math.round(Math.min(a,Math.max(Q,t)))}function De(t){try{let e=te()?.getItem(ve),a=e==null?Number.NaN:Number(e);return O(Number.isFinite(a)?a:we,t)}catch{return O(we,t)}}function ie(t){try{te()?.setItem(ve,String(Math.round(t)))}catch{}}function Ie(t,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&t.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Me(t){return t.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===t.cwd)?.worktree.branch}function Ee(t,e){let a=Math.max(0,Math.floor((e-t)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function Le(t){let e=t.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),s=0;for(let d of t)s=(s*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:s}}function te(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function cn(t){return t.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Ae=`:root {
  --ak-border: var(--dsw-alias-border-l1, #e4e4e7);
  --ak-muted: var(--dsw-alias-label-secondary, #71717a);
  --ak-hover: var(--dsw-alias-interactive-bg-hover, rgb(0 0 0 / 5%));
  --ak-accent: var(--dsw-alias-brand-primary, #6d96dc);
}

.ak-root {
  position: relative;
  box-sizing: border-box;
  display: flex;
  flex: 1 1 auto;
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

.ak-main {
  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  width: 100%;
  min-width: 0;
  min-height: 0;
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

.ak-heading {
  display: flex;
  align-items: center;
  gap: 8px;
  min-width: 0;
}

.ak-heading-icon {
  display: inline-flex;
  flex: none;
  color: var(--ak-muted);
}

.ak-title {
  margin: 0;
  font-size: 15px;
  font-weight: 600;
  line-height: 1.2;
  white-space: nowrap;
}

.ak-title-count {
  color: var(--ak-muted);
  font-size: 11px;
  font-variant-numeric: tabular-nums;
}

.ak-toolbar-spacer {
  flex: 1;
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
  transition: border-color 0.12s ease, box-shadow 0.12s ease, opacity 0.12s ease;
}

.ak-column[data-dragging="true"] {
  opacity: 0.5;
}

.ak-column[data-drop-target="true"] {
  border-color: var(--ak-accent);
  box-shadow: 0 0 0 1px var(--ak-accent) inset;
}

.ak-column-header {
  display: flex;
  flex: none;
  align-items: center;
  gap: 6px;
  min-height: 44px;
  padding: 10px 12px 8px;
  border-radius: 13px 13px 0 0;
  cursor: grab;
  user-select: none;
}

.ak-column-header:active {
  cursor: grabbing;
}

.ak-column-header:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary, #6283b1);
  outline-offset: -2px;
}

.ak-column-grip {
  display: inline-flex;
  flex: none;
  color: var(--ak-muted);
  opacity: 0.45;
}

.ak-column-header:hover .ak-column-grip,
.ak-column-header:focus-visible .ak-column-grip {
  opacity: 0.9;
}

.ak-column-name {
  display: flex;
  flex: 1;
  align-items: center;
  gap: 8px;
  min-width: 0;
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
  background: var(--ak-accent);
}

.ak-column-dot[data-column="idle"] {
  background: var(--dsw-alias-state-idle-primary, #8a8a93);
}

.ak-column-dot[data-column="archived"] {
  background: var(--ak-muted);
}

.ak-column-count {
  flex: none;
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
  border-color: var(--ak-accent);
}

.ak-root .ak-card[aria-disabled="true"] {
  cursor: default;
  opacity: 0.68;
}

.ak-root .ak-card[aria-disabled="true"]:hover {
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
  position: absolute;
  inset-block-start: var(--dsh-frame-top-clearance, 0px);
  inset-block-end: 0;
  inset-inline: 0;
  z-index: 59;
  background: color-mix(in srgb, var(--dsw-alias-bg-base, #000) 28%, transparent);
  backdrop-filter: blur(1px);
}

.ak-drawer {
  position: absolute;
  inset-block-start: var(--dsh-frame-top-clearance, 0px);
  inset-block-end: 0;
  inset-inline: 0 auto;
  z-index: 60;
  display: flex;
  flex-direction: column;
  width: min(760px, 96vw);
  max-width: 100%;
  margin: 0;
  padding: 0;
  overflow: hidden;
  border: 0;
  border-inline-end: 1px solid var(--ak-border);
  border-radius: 0 16px 16px 0;
  background: var(--dsw-alias-bg-base, Canvas);
  color: var(--dsw-alias-label-primary, CanvasText);
  box-shadow: var(--dsw-elevation-prominent, 18px 0 50px rgb(0 0 0 / 18%));
  outline: none;
}

.ak-drawer[data-resizing="true"] {
  cursor: col-resize;
  user-select: none;
}

.ak-drawer-resize {
  position: absolute;
  inset-block: 0;
  inset-inline-start: auto;
  inset-inline-end: 0;
  z-index: 2;
  width: 10px;
  cursor: col-resize;
  touch-action: none;
  outline: none;
}

.ak-drawer-resize::after {
  content: "";
  position: absolute;
  inset-block: 0;
  inset-inline-start: auto;
  inset-inline-end: 4px;
  width: 1px;
  background: var(--ak-border);
  transition: background 0.12s ease, width 0.12s ease;
}

.ak-drawer-resize:hover::after,
.ak-drawer-resize:focus-visible::after,
.ak-drawer[data-resizing="true"] .ak-drawer-resize::after {
  width: 2px;
  background: var(--ak-accent);
}

.ak-drawer-header {
  display: flex;
  flex: none;
  align-items: flex-start;
  justify-content: space-between;
  gap: 12px;
  padding: 12px 16px;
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
    width: 100% !important;
    max-width: 100%;
    border-inline-start: 0;
    border-inline-end: 0;
    border-radius: 0;
  }

  .ak-drawer-resize {
    display: none;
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


.ak-chat {
  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  min-height: 0;
  width: 100%;
}

.ak-chat-header {
  display: flex;
  flex: none;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  min-height: 56px;
  padding: 8px 16px;
  border-bottom: 1px solid var(--ak-border);
}

.ak-chat-heading {
  display: flex;
  flex-direction: column;
  gap: 2px;
  min-width: 0;
}

.ak-chat-eyebrow {
  overflow: hidden;
  color: var(--ak-muted);
  font-size: 11px;
  font-weight: 600;
  letter-spacing: 0.04em;
  text-overflow: ellipsis;
  text-transform: uppercase;
  white-space: nowrap;
}

.ak-chat-title {
  margin: 0;
  overflow: hidden;
  font-size: 16px;
  font-weight: 600;
  line-height: 1.3;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.ak-chat-actions {
  display: flex;
  flex: none;
  align-items: center;
  gap: 4px;
}

.ak-chat-body {
  display: flex;
  flex: 1 1 auto;
  width: 100%;
  min-height: 0;
}

.ak-chat-body > * {
  flex: 1 1 auto;
  min-height: 0;
}

@media (max-width: 720px) {
  .ak-chat-eyebrow {
    display: none;
  }
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(t){let e=t("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function s({name:d,size:p=16}){return e.createElement("svg",{"aria-hidden":"true",width:p,height:p,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(d){let{Button:p,SearchInput:j,SidebarThreadCard:X}=d.coreUi,_;d.inject(["uiAnimations"],i=>{_=v=>i.uiAnimations.play("drawer-left",v)});let m;d.inject(["sidebarRight"],i=>{m=()=>i.sidebarRight.toggleExpanded()});let f,C,F=null,K={reference:void 0,sessionId:void 0},A=new Set,Y={getSnapshot:()=>K,subscribe(i){return A.add(i),()=>{A.delete(i)}}};function se(){K={reference:f,sessionId:C};for(let i of A)i()}function R(){let i=F,v=f;F=null,f=void 0,C=void 0,se(),window.requestAnimationFrame(()=>{i?.isConnected&&i.focus(),v?.release()})}function We(i){if(C===i)return!0;let v=document.activeElement;F=v instanceof HTMLElement?v:null;let S;try{S=d.sessions.retain(i,{source:"kanban"})}catch(N){return console.error("[amirreza-ui-kanban] could not open the thread",N),!1}S.ready.catch(N=>{console.error("[amirreza-ui-kanban] opening the thread failed",N)});let u=f;return f=S,C=i,se(),u!==void 0&&window.requestAnimationFrame(()=>u.release()),d.uiWorkspace.openSession(i),!0}function de(i){return e.createElement(e.Fragment,null,i.renderSlot("conversation.session",{view:"chat"}))}function Be({renderFactorySlot:i,useSession:v,useConversation:S,useSessions:u,sessionId:N}){let x=v(c=>c),W=S(c=>c),T=u(c=>c.byId[N]?.blank),I=x?.blank??!0,D=x?.awaitingFirstTurn??!1,g=x?.running??!1,y=x?.promptAttempted??!1,z=x?.openState??"loading",B=(W?.activeTargets.size??0)>0||!I&&!D||g?"active":y?"engaging":"blank",U=B==="blank"&&z==="loading"&&T!==!0,P=B==="blank"&&(z==="open"||T===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},i("conversation.content",{variant:"embedded",phase:U?"settling":P?"hero":"active",hero:P},{slots:{views:de}}))}function Pe({title:i,subtitle:v,running:S,close:u,children:N}){let x=e.useRef(null),W=e.useRef(S),[T,I]=e.useState(()=>De(window.innerWidth)),D=e.useRef(T),g=e.useRef(!1),[y,z]=e.useState(!1);W.current=S,D.current=T;function k(){return x.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let r=()=>{I(b=>O(b,k()))};return window.addEventListener("resize",r),()=>window.removeEventListener("resize",r)},[]),e.useLayoutEffect(()=>{let r=x.current;if(r===null)return;r.focus({preventScroll:!0}),_?.(r);let b=l=>{if(l.key==="Tab"){let E=[...r.querySelectorAll('a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])')].filter(Z=>Z.offsetParent!==null||Z===document.activeElement);if(E.length===0)return;let L=E[0],V=E[E.length-1];if(document.activeElement===r){l.preventDefault(),(l.shiftKey?V:L)?.focus();return}!l.shiftKey&&document.activeElement===V?(l.preventDefault(),L?.focus()):l.shiftKey&&document.activeElement===L&&(l.preventDefault(),V?.focus());return}if(l.key!=="Escape"||l.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let G=r.querySelector("[data-conversation-content]");W.current&&G?.contains(document.activeElement)===!0||(l.preventDefault(),u())};return document.addEventListener("keydown",b),()=>{document.removeEventListener("keydown",b)}},[u]);function B(r){let l=x.current?.parentElement?.getBoundingClientRect().left??0;I(O(r-l,k()))}function U(r){r.button===0&&(r.preventDefault(),g.current=!0,z(!0),r.currentTarget.setPointerCapture(r.pointerId))}function P(r){g.current&&B(r.clientX)}function M(r){g.current&&(g.current=!1,z(!1),r.currentTarget.hasPointerCapture(r.pointerId)&&r.currentTarget.releasePointerCapture(r.pointerId),ie(D.current))}function c(r){let b;if(r.key==="ArrowRight"?b=D.current+24:r.key==="ArrowLeft"?b=D.current-24:r.key==="Home"?b=Q:r.key==="End"&&(b=ne(k())),b===void 0)return;r.preventDefault();let l=O(b,k());I(l),ie(l)}return e.createElement(e.Fragment,null,e.createElement("div",{className:"ak-drawer-backdrop","aria-hidden":"true",onClick:u}),e.createElement("div",{ref:x,className:"ak-drawer","data-resizing":y||void 0,style:{width:T},role:"dialog","aria-modal":"true","aria-label":i,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},v),e.createElement("h2",{className:"ak-drawer-title"},i)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(p,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:u},e.createElement(s,{name:"close"})))),N,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":Q,"aria-valuemax":Math.round(ne(k())),"aria-valuenow":Math.round(T),tabIndex:0,onPointerDown:U,onPointerMove:P,onPointerUp:M,onPointerCancel:M,onLostPointerCapture:M,onKeyDown:c})))}function He({renderSlot:i,renderFactorySlot:v,SessionProvider:S,sessionId:u,useSession:N,useConversation:x,useSessions:W,useWorkspaces:T,useSessionStatus:I,useContextMenu:D}){let g=W(n=>n),y=T(n=>n),z=I(n=>n),k=N(n=>n),B=x(n=>n),{getTriggerProps:U}=D(),[P,M]=e.useState("board"),c=e.useSyncExternalStore(Y.subscribe,Y.getSnapshot),[r,b]=e.useState(Te),[l,G]=e.useState(""),[E,L]=e.useState(null),[V,Z]=e.useState(()=>Date.now()),[Oe,le]=e.useState(null),q=e.useRef(null),[je,$]=e.useState(null),re=e.useMemo(()=>Se(y,g,z,l),[y,g,z,l]),_e=e.useMemo(()=>Ce(re,r),[re,r]),ae=re.reduce((n,o)=>n+o.cards.length,0),Fe=g.phase==="ready"&&(y.phase==="ready"||y.state==="error"),ue=u===void 0?void 0:g.byId[u]?.blank,Ke=k?.blank??!0,Ue=k?.running??!1,ce=(B?.activeTargets.size??0)>0||!Ke&&!(k?.awaitingFirstTurn??!1)||Ue?"active":k?.promptAttempted?"engaging":"blank",Ve=ce==="blank"&&(k?.openState??"cold")==="loading"&&ue!==!0,pe=u===void 0||ce==="blank"&&((k?.openState??"cold")==="open"||ue===!0),qe=Ve?"settling":pe?"hero":"active",$e=u===void 0?"New thread":g.byId[u]?.displayTitle??"Thread",Je=u===void 0?"Conversation":oe(y,g,u),Qe=c.sessionId===void 0?!1:z.get(c.sessionId)?.running??!1;e.useEffect(()=>{let n=window.setInterval(()=>Z(Date.now()),6e4);return()=>window.clearInterval(n)},[]),e.useEffect(()=>()=>R(),[]);let Xe=c.sessionId===void 0?"":g.byId[c.sessionId]?.displayTitle??"Thread",Ye=c.sessionId===void 0?"Thread":oe(y,g,c.sessionId);function me(n,o){let w=Ne(r,n,o);w.every((h,J)=>h===r[J])||(b(w),ze(w))}function fe(n,o){let w=r.indexOf(n),h=r[w+o];h!==void 0&&me(n,h)}function Re(n,o){q.current=o,le(o),$(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function ge(){q.current=null,le(null),$(null)}function Ge(n,o){if(q.current!==null){if(q.current===o){$(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",$(o)}}function Ze(n,o){n.preventDefault();let w=n.dataTransfer.getData("text/plain"),h=q.current??r.find(J=>J===w)??null;ge(),h!==null&&h!==o&&me(h,o)}function en(){R(),M("chat")}function nn(){M("board")}function tn(n){let o=n.session.displayTitle||"Untitled thread",w=Ie(n.session,n.status),h=Me(n.session),J=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),he=h??J,rn=c.sessionId===n.session.id,be=new Date(n.session.updatedAt),an=Le(n.project),on={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement(X,{...U(on),key:n.session.id,className:"ak-card",isActive:rn,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:an,activity:w===void 0?e.createElement("time",{dateTime:be.toISOString(),title:be.toLocaleString()},Ee(n.session.updatedAt,V)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":w.tone},w.label),detail:he===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(s,{name:h===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:h??n.session.cwd},he)),onClick:()=>{n.archived||(We(n.session.id)?L(null):L("Could not open this thread. Try again."))}})}return P==="chat"?e.createElement("div",{className:"ak-root"},e.createElement("div",{className:"ak-chat"},e.createElement("header",{className:"ak-chat-header"},e.createElement("div",{className:"ak-chat-heading"},e.createElement("span",{className:"ak-chat-eyebrow"},Je),e.createElement("h1",{className:"ak-chat-title"},$e)),e.createElement("div",{className:"ak-chat-actions"},e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the board",onClick:nn},e.createElement(s,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board")),u===void 0||m===void 0?null:e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>m?.()},e.createElement(s,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail")))),e.createElement("div",{className:"ak-chat-body"},v("conversation.content",{variant:"main",phase:qe,hero:pe},{slots:{views:de}})))):e.createElement("div",{className:"ak-root","data-amirreza-kanban":""},e.createElement("div",{className:"ak-main",inert:c.reference!==void 0},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(s,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},ae)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(j,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:l,onChange:n=>G(n.currentTarget.value)})),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:en},e.createElement(s,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(s,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),u===void 0||m===void 0?null:e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>m?.()},e.createElement(s,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),E===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,E),e.createElement(p,{size:"xs",onClick:()=>L(null)},"Dismiss")),y.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,y.error?.message??"Project names are unavailable; showing folder names instead.")):null,Fe?ae===0&&l.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):ae===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",l.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(p,{size:"xs",className:"ak-toolbar-button",onClick:()=>G("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},_e.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":Oe===n.id||void 0,"data-drop-target":je===n.id||void 0,"aria-label":n.title,onDragOver:o=>Ge(o,n.id),onDragLeave:o=>{let w=o.relatedTarget;w instanceof Node&&o.currentTarget.contains(w)||$(h=>h===n.id?null:h)},onDrop:o=>Ze(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>Re(o,n.id),onDragEnd:ge,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),fe(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),fe(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(s,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(tn))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),c.reference!==void 0&&c.sessionId!==void 0?e.createElement(Pe,{title:Xe||"Thread",subtitle:Ye,running:Qe,close:R},e.createElement(S,{session:c.reference},i("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let i=document.createElement("style");return i.dataset.dshKanban="",i.textContent=Ae,document.head.append(i),()=>i.remove()},"kanban: styles"),d.effect(()=>{let i=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(i),R()}},"kanban: main takeover"),d.slots.inject("main.conversation",()=>d.slots.register({name:"main.conversation",priority:-1,children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},He)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},Be))}}}});})();
