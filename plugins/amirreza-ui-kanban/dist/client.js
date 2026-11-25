"use strict";(()=>{var B=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],Q=B.map(({id:r})=>r),$=360,Re=1100,me=760,fe="amirreza-kanban.columns",ge="amirreza-kanban.drawerWidth";function Je(r,e,o){return o?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&r.running===!0?"running":"idle"}function he(r){let e=new Map;for(let o of r.items)for(let s of o.sessionIds)e.has(s)||e.set(s,o);return e}function we(r,e){let o=e.get(r.id);return o!==void 0?o.title:r.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function be(r,e,o){let s=e.byId[o];return s===void 0?"Thread":we(s,he(r))}function ve(r,e,o,s){let d=new Set(r.archivedSessionIds),p=he(r),_=Qe(s),q=[];for(let h of e.ids){let w=e.byId[h];if(w===void 0||w.origin==="subagent"||w.blank&&(w.retainedBy.mainView??0)===0)continue;let E=we(w,p),V=`${E} ${w.displayTitle} ${w.cwd??""}`.toLowerCase();if(!_.every(L=>V.includes(L)))continue;let R=o.get(h),F=d.has(h);q.push({session:w,status:R,column:Je(w,R,F),archived:F,project:E})}let j=new Map(B.map(({id:h})=>[h,[]]));for(let h of q)j.get(h.column)?.push(h);return B.map(h=>({...h,cards:(j.get(h.id)??[]).sort((w,E)=>E.session.updatedAt-w.session.updatedAt)}))}function Xe(r){if(r===void 0||r.length!==B.length)return!1;let e=new Set(r);return e.size===B.length&&B.every(({id:o})=>e.has(o))}function Ye(r){return Xe(r)?[...r]:[...Q]}function ke(r,e){let o=new Map(r.map(s=>[s.id,s]));return e.flatMap(s=>{let d=o.get(s);return d===void 0?[]:[d]})}function xe(r,e,o){let s=r.indexOf(e),d=r.indexOf(o);if(s<0||d<0||s===d)return[...r];let p=[...r];p.splice(s,1);let _=p.indexOf(o);return p.splice(_,0,e),p}function ye(){try{let r=Z()?.getItem(fe);if(r==null)return[...Q];let e=JSON.parse(r);return Array.isArray(e)?Ye(e.filter(o=>typeof o=="string")):[...Q]}catch{return[...Q]}}function Se(r){try{Z()?.setItem(fe,JSON.stringify(r))}catch{}}function G(r){return Math.max($,Math.min(Re,r*.96))}function H(r,e){let o=G(e);return Math.round(Math.min(o,Math.max($,r)))}function Ce(r){try{let e=Z()?.getItem(ge),o=e==null?Number.NaN:Number(e);return H(Number.isFinite(o)?o:me,r)}catch{return H(me,r)}}function ae(r){try{Z()?.setItem(ge,String(Math.round(r)))}catch{}}function Ie(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&r.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Te(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function Ne(r,e){let o=Math.max(0,Math.floor((e-r)/6e4));return o<1?"Now":o<60?`${o}m`:o<1440?`${Math.floor(o/60)}h`:`${Math.floor(o/1440)}d`}function De(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],o=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),s=0;for(let d of r)s=(s*31+(d.codePointAt(0)??0))%4;return{initials:o.toUpperCase(),tone:s}}function Z(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function Qe(r){return r.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var ze=`:root {
  --ak-border: var(--dsw-alias-border-l1, #e4e4e7);
  --ak-muted: var(--dsw-alias-label-secondary, #71717a);
  --ak-hover: var(--dsw-alias-interactive-bg-hover, rgb(0 0 0 / 5%));
  --ak-accent: var(--dsw-alias-brand-primary, #6d96dc);
}

.ak-root {
  position: relative;
  display: flex;
  flex: 1 1 auto;
  width: 100%;
  height: 100%;
  min-width: 0;
  min-height: 0;
  overflow: hidden;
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
  inset: 0;
  z-index: 59;
  background: color-mix(in srgb, var(--dsw-alias-bg-base, #000) 28%, transparent);
  backdrop-filter: blur(1px);
}

.ak-drawer {
  position: absolute;
  inset-block: 0;
  inset-inline: auto 0;
  z-index: 60;
  display: flex;
  flex-direction: column;
  width: min(760px, 96vw);
  max-width: 100%;
  height: 100%;
  max-height: 100%;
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

.ak-drawer[data-resizing="true"] {
  cursor: col-resize;
  user-select: none;
}

.ak-drawer-resize {
  position: absolute;
  inset-block: 0;
  inset-inline-start: 0;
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
  inset-inline-start: 4px;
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

/* The Board is a Conversation View: hide its composer and transcript width handles. */
[data-conversation-content]:has([data-amirreza-kanban]) [data-composer-seat] {
  display: none;
}

[data-conversation-content]:has([data-amirreza-kanban]) [data-width-handle] {
  display: none;
}

[data-conversation-content]:has([data-amirreza-kanban]) [data-conversation-scroll] {
  overflow: hidden;
}

[data-conversation-content]:has([data-amirreza-kanban]) [data-slot="conversation.session"] > div {
  flex: 1 1 auto;
  min-height: 0;
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(r){let e=r("react"),o={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12"};function s({name:d,size:p=16}){return e.createElement("svg",{"aria-hidden":"true",width:p,height:p,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:o[d]}))}return{inject:["slots","layout","sessions","coreUi"],apply(d){let{Button:p,SearchInput:_,SidebarThreadCard:q}=d.coreUi,j="kanban",h="dsh.conversation.",w="amirreza-kanban.defaultView",E;d.inject(["uiAnimations"],t=>{E=l=>t.uiAnimations.play("drawer",l)});function V(t){try{let l=window.localStorage.getItem(t),u=l===null?{}:JSON.parse(l),c=typeof u=="object"&&u!==null?u:{};window.localStorage.setItem(t,JSON.stringify({...c,view:j}))}catch{}}function R(){try{if(window.localStorage.getItem(w)!==null)return;for(let t=0;t<window.localStorage.length;t++){let l=window.localStorage.key(t);l!==null&&l.startsWith(h)&&V(l)}window.localStorage.setItem(w,"1")}catch{}}function F(){let t=d.sessions.list.getSnapshot();for(let l of t.ids){let u=`${h}${l}`;try{let c=window.localStorage.getItem(u);if(c===null){V(u);continue}let v=JSON.parse(c);if(typeof v=="object"&&v!==null&&typeof v.view=="string")continue;V(u)}catch{}}}let L,J,ee=null,oe={reference:void 0,sessionId:void 0},ne=new Set,ie={getSnapshot:()=>oe,subscribe(t){return ne.add(t),()=>{ne.delete(t)}}};function se(){oe={reference:L,sessionId:J};for(let t of ne)t()}function re(){let t=ee,l=L;ee=null,L=void 0,J=void 0,se(),window.requestAnimationFrame(()=>{t?.isConnected&&t.focus(),l?.release()})}function Me(t){if(J===t)return!0;let l=document.activeElement;ee=l instanceof HTMLElement?l:null;let u;try{u=d.sessions.retain(t,{source:"kanban"})}catch(v){return console.error("[amirreza-ui-kanban] could not open the thread",v),!1}u.ready.catch(v=>{console.error("[amirreza-ui-kanban] opening the thread failed",v)});let c=L;return L=u,J=t,se(),c!==void 0&&window.requestAnimationFrame(()=>c.release()),!0}function Ee(t){return e.createElement(e.Fragment,null,t.renderSlot("conversation.session",{view:"chat"}))}function Le({renderFactorySlot:t,useSession:l,useConversation:u,useSessions:c,sessionId:v}){let C=l(a=>a),A=u(a=>a),k=c(a=>a.byId[v]?.blank),x=C?.blank??!0,I=C?.awaitingFirstTurn??!1,M=C?.running??!1,m=C?.promptAttempted??!1,y=C?.openState??"loading",T=(A?.activeTargets.size??0)>0||!x&&!I||M?"active":m?"engaging":"blank",W=T==="blank"&&y==="loading"&&k!==!0,D=T==="blank"&&(y==="open"||k===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},t("conversation.content",{variant:"embedded",phase:W?"settling":D?"hero":"active",hero:D},{slots:{views:Ee}}))}function Ae({title:t,subtitle:l,running:u,close:c,children:v}){let C=e.useRef(null),A=e.useRef(u),[k,x]=e.useState(()=>Ce(window.innerWidth)),I=e.useRef(k),M=e.useRef(!1),[m,y]=e.useState(!1);A.current=u,I.current=k,e.useEffect(()=>{let a=()=>{x(S=>H(S,window.innerWidth))};return window.addEventListener("resize",a),()=>window.removeEventListener("resize",a)},[]),e.useLayoutEffect(()=>{let a=C.current;if(a===null)return;a.focus({preventScroll:!0}),E?.(a);let S=f=>{if(f.key==="Tab"){let N=[...a.querySelectorAll('a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])')].filter(P=>P.offsetParent!==null||P===document.activeElement);if(N.length===0)return;let K=N[0],z=N[N.length-1];if(document.activeElement===a){f.preventDefault(),(f.shiftKey?z:K)?.focus();return}!f.shiftKey&&document.activeElement===z?(f.preventDefault(),K?.focus()):f.shiftKey&&document.activeElement===K&&(f.preventDefault(),z?.focus());return}if(f.key!=="Escape"||f.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let Y=a.querySelector("[data-conversation-content]");A.current&&Y?.contains(document.activeElement)===!0||(f.preventDefault(),c())};return document.addEventListener("keydown",S),()=>{document.removeEventListener("keydown",S)}},[c]);function X(a){x(H(window.innerWidth-a,window.innerWidth))}function T(a){a.button===0&&(a.preventDefault(),M.current=!0,y(!0),a.currentTarget.setPointerCapture(a.pointerId))}function W(a){M.current&&X(a.clientX)}function D(a){M.current&&(M.current=!1,y(!1),a.currentTarget.hasPointerCapture(a.pointerId)&&a.currentTarget.releasePointerCapture(a.pointerId),ae(I.current))}function O(a){let S;if(a.key==="ArrowLeft"?S=I.current+24:a.key==="ArrowRight"?S=I.current-24:a.key==="Home"?S=G(window.innerWidth):a.key==="End"&&(S=$),S===void 0)return;a.preventDefault();let f=H(S,window.innerWidth);x(f),ae(f)}return e.createElement(e.Fragment,null,e.createElement("div",{className:"ak-drawer-backdrop","aria-hidden":"true",onClick:c}),e.createElement("div",{ref:C,className:"ak-drawer","data-resizing":m||void 0,style:{width:k},role:"dialog","aria-modal":"true","aria-label":t,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},l),e.createElement("h2",{className:"ak-drawer-title"},t)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(p,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:c},e.createElement(s,{name:"close"})))),v,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":$,"aria-valuemax":Math.round(G(window.innerWidth)),"aria-valuenow":Math.round(k),tabIndex:0,onPointerDown:T,onPointerMove:W,onPointerUp:D,onPointerCancel:D,onLostPointerCapture:D,onKeyDown:O})))}function We({openView:t,renderSlot:l,SessionProvider:u,useSessions:c,useWorkspaces:v,useSessionStatus:C,useContextMenu:A}){let k=c(n=>n),x=v(n=>n),I=C(n=>n),{getTriggerProps:M}=A(),m=e.useSyncExternalStore(ie.subscribe,ie.getSnapshot),[y,X]=e.useState(ye),[T,W]=e.useState(""),[D,O]=e.useState(null),[a,S]=e.useState(()=>Date.now()),[f,Y]=e.useState(null),N=e.useRef(null),[K,z]=e.useState(null),P=e.useMemo(()=>ve(x,k,I,T),[x,k,I,T]),Oe=e.useMemo(()=>ke(P,y),[P,y]),te=P.reduce((n,i)=>n+i.cards.length,0),Pe=k.phase==="ready"&&(x.phase==="ready"||x.state==="error"),Be=m.sessionId===void 0?!1:I.get(m.sessionId)?.running??!1;e.useEffect(()=>{let n=window.setInterval(()=>S(Date.now()),6e4);return()=>window.clearInterval(n)},[]),e.useEffect(()=>()=>re(),[]);let He=m.sessionId===void 0?"":k.byId[m.sessionId]?.displayTitle??"Thread",_e=m.sessionId===void 0?"Thread":be(x,k,m.sessionId);function de(n,i){let b=xe(y,n,i);b.every((g,U)=>g===y[U])||(X(b),Se(b))}function le(n,i){let b=y.indexOf(n),g=y[b+i];g!==void 0&&de(n,g)}function je(n,i){N.current=i,Y(i),z(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",i)}function ue(){N.current=null,Y(null),z(null)}function Ve(n,i){if(N.current!==null){if(N.current===i){z(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",z(i)}}function Fe(n,i){n.preventDefault();let b=n.dataTransfer.getData("text/plain"),g=N.current??y.find(U=>U===b)??null;ue(),g!==null&&g!==i&&de(g,i)}function Ke(n){let i=n.session.displayTitle||"Untitled thread",b=Ie(n.session,n.status),g=Te(n.session),U=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ce=g??U,Ue=m.sessionId===n.session.id,pe=new Date(n.session.updatedAt),$e=De(n.project),qe={kind:"session",value:{sessionId:n.session.id,displayTitle:i}};return e.createElement(q,{...M(qe),key:n.session.id,className:"ak-card",isActive:Ue,"aria-disabled":n.archived||void 0,"aria-label":`${i} in ${n.project}${n.archived?" (archived)":""}`,title:i,workspace:n.project,badge:$e,activity:b===void 0?e.createElement("time",{dateTime:pe.toISOString(),title:pe.toLocaleString()},Ne(n.session.updatedAt,a)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":b.tone},b.label),detail:ce===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(s,{name:g===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:g??n.session.cwd},ce)),onClick:()=>{n.archived||(Me(n.session.id)?O(null):O("Could not open this thread. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-kanban":""},e.createElement("div",{className:"ak-main",inert:m.reference!==void 0},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(s,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},te)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(_,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:T,onChange:n=>W(n.currentTarget.value)})),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:()=>t("chat","")},e.createElement(s,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(s,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation"))),D===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,D),e.createElement(p,{size:"xs",onClick:()=>O(null)},"Dismiss")),x.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,x.error?.message??"Project names are unavailable; showing folder names instead.")):null,Pe?te===0&&T.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):te===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",T.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(p,{size:"xs",className:"ak-toolbar-button",onClick:()=>W("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},Oe.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":f===n.id||void 0,"data-drop-target":K===n.id||void 0,"aria-label":n.title,onDragOver:i=>Ve(i,n.id),onDragLeave:i=>{let b=i.relatedTarget;b instanceof Node&&i.currentTarget.contains(b)||z(g=>g===n.id?null:g)},onDrop:i=>Fe(i,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:i=>je(i,n.id),onDragEnd:ue,onKeyDown:i=>{i.key==="ArrowLeft"?(i.preventDefault(),le(n.id,-1)):i.key==="ArrowRight"&&(i.preventDefault(),le(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(s,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(Ke))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),m.reference!==void 0&&m.sessionId!==void 0?e.createElement(Ae,{title:He||"Thread",subtitle:_e,running:Be,close:re},e.createElement(u,{session:m.reference},l("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let t=document.createElement("style");return t.dataset.dshKanban="",t.textContent=ze,document.head.append(t),()=>t.remove()},"kanban: styles"),d.effect(()=>(R(),F(),d.sessions.list.subscribe(F)),"kanban: default view"),d.effect(()=>{let t=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(t),re()}},"kanban: main takeover"),d.slots.inject("conversation.view",()=>d.slots.register({name:"conversation.view",id:j,order:5,label:"Board",children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},We)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},Le))}}}});})();
