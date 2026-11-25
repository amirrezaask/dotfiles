"use strict";(()=>{var j=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],Z=j.map(({id:r})=>r),q=360,Je=1100,ge=760,he="amirreza-kanban.columns",be="amirreza-kanban.drawerWidth";function Xe(r,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&r.running===!0?"running":"idle"}function we(r){let e=new Map;for(let a of r.items)for(let s of a.sessionIds)e.has(s)||e.set(s,a);return e}function ve(r,e){let a=e.get(r.id);return a!==void 0?a.title:r.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function ke(r,e,a){let s=e.byId[a];return s===void 0?"Thread":ve(s,we(r))}function xe(r,e,a,s){let d=new Set(r.archivedSessionIds),p=we(r),F=Ge(s),J=[];for(let h of e.ids){let b=e.byId[h];if(b===void 0||b.origin==="subagent"||b.blank&&(b.retainedBy.mainView??0)===0)continue;let L=ve(b,p),U=`${L} ${b.displayTitle} ${b.cwd??""}`.toLowerCase();if(!F.every(Y=>U.includes(Y)))continue;let B=a.get(h),X=d.has(h);J.push({session:b,status:B,column:Xe(b,B,X),archived:X,project:L})}let K=new Map(j.map(({id:h})=>[h,[]]));for(let h of J)K.get(h.column)?.push(h);return j.map(h=>({...h,cards:(K.get(h.id)??[]).sort((b,L)=>L.session.updatedAt-b.session.updatedAt)}))}function Ye(r){if(r===void 0||r.length!==j.length)return!1;let e=new Set(r);return e.size===j.length&&j.every(({id:a})=>e.has(a))}function Qe(r){return Ye(r)?[...r]:[...Z]}function ye(r,e){let a=new Map(r.map(s=>[s.id,s]));return e.flatMap(s=>{let d=a.get(s);return d===void 0?[]:[d]})}function Se(r,e,a){let s=r.indexOf(e),d=r.indexOf(a);if(s<0||d<0||s===d)return[...r];let p=[...r];p.splice(s,1);let F=p.indexOf(a);return p.splice(F,0,e),p}function Ce(){try{let r=ne()?.getItem(he);if(r==null)return[...Z];let e=JSON.parse(r);return Array.isArray(e)?Qe(e.filter(a=>typeof a=="string")):[...Z]}catch{return[...Z]}}function Ie(r){try{ne()?.setItem(he,JSON.stringify(r))}catch{}}function ee(r){return Math.max(q,Math.min(Je,r*.96))}function V(r,e){let a=ee(e);return Math.round(Math.min(a,Math.max(q,r)))}function Te(r){try{let e=ne()?.getItem(be),a=e==null?Number.NaN:Number(e);return V(Number.isFinite(a)?a:ge,r)}catch{return V(ge,r)}}function ie(r){try{ne()?.setItem(be,String(Math.round(r)))}catch{}}function Ne(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&r.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function De(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function ze(r,e){let a=Math.max(0,Math.floor((e-r)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function Me(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),s=0;for(let d of r)s=(s*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:s}}function ne(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function Ge(r){return r.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Ee=`:root {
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

/* Hide the stock Conversation header while the Board View is active. */
[data-slot="conversation.header"]:has(~ * [data-amirreza-kanban]) {
  display: none;
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(r){let e=r("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function s({name:d,size:p=16}){return e.createElement("svg",{"aria-hidden":"true",width:p,height:p,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","coreUi"],apply(d){let{Button:p,SearchInput:F,SidebarThreadCard:J}=d.coreUi,K="kanban",h="dsh.conversation.",b="amirreza-kanban.defaultView",L;d.inject(["uiAnimations"],t=>{L=l=>t.uiAnimations.play("drawer-left",l)});let U;d.inject(["sidebarRight"],t=>{U=()=>t.sidebarRight.toggleExpanded()});function B(t){try{let l=window.localStorage.getItem(t),u=l===null?{}:JSON.parse(l),m=typeof u=="object"&&u!==null?u:{};window.localStorage.setItem(t,JSON.stringify({...m,view:K}))}catch{}}function X(){try{if(window.localStorage.getItem(b)!==null)return;for(let t=0;t<window.localStorage.length;t++){let l=window.localStorage.key(t);l!==null&&l.startsWith(h)&&B(l)}window.localStorage.setItem(b,"1")}catch{}}function Y(){let t=d.sessions.list.getSnapshot();for(let l of t.ids){let u=`${h}${l}`;try{let m=window.localStorage.getItem(u);if(m===null){B(u);continue}let k=JSON.parse(m);if(typeof k=="object"&&k!==null&&typeof k.view=="string")continue;B(u)}catch{}}}let R,Q,re=null,se={reference:void 0,sessionId:void 0},te=new Set,de={getSnapshot:()=>se,subscribe(t){return te.add(t),()=>{te.delete(t)}}};function le(){se={reference:R,sessionId:Q};for(let t of te)t()}function ae(){let t=re,l=R;re=null,R=void 0,Q=void 0,le(),window.requestAnimationFrame(()=>{t?.isConnected&&t.focus(),l?.release()})}function Le(t){if(Q===t)return!0;let l=document.activeElement;re=l instanceof HTMLElement?l:null;let u;try{u=d.sessions.retain(t,{source:"kanban"})}catch(k){return console.error("[amirreza-ui-kanban] could not open the thread",k),!1}u.ready.catch(k=>{console.error("[amirreza-ui-kanban] opening the thread failed",k)});let m=R;return R=u,Q=t,le(),m!==void 0&&window.requestAnimationFrame(()=>m.release()),!0}function Ae(t){return e.createElement(e.Fragment,null,t.renderSlot("conversation.session",{view:"chat"}))}function We({renderFactorySlot:t,useSession:l,useConversation:u,useSessions:m,sessionId:k}){let C=l(N=>N),P=u(N=>N),x=m(N=>N.byId[k]?.blank),y=C?.blank??!0,I=C?.awaitingFirstTurn??!1,z=C?.running??!1,f=C?.promptAttempted??!1,S=C?.openState??"loading",T=(P?.activeTargets.size??0)>0||!y&&!I||z?"active":f?"engaging":"blank",H=T==="blank"&&S==="loading"&&x!==!0,A=T==="blank"&&(S==="open"||x===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},t("conversation.content",{variant:"embedded",phase:H?"settling":A?"hero":"active",hero:A},{slots:{views:Ae}}))}function Oe({title:t,subtitle:l,running:u,close:m,children:k}){let C=e.useRef(null),P=e.useRef(u),[x,y]=e.useState(()=>Te(window.innerWidth)),I=e.useRef(x),z=e.useRef(!1),[f,S]=e.useState(!1);P.current=u,I.current=x;function M(){return C.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let i=()=>{y(w=>V(w,M()))};return window.addEventListener("resize",i),()=>window.removeEventListener("resize",i)},[]),e.useLayoutEffect(()=>{let i=C.current;if(i===null)return;i.focus({preventScroll:!0}),L?.(i);let w=c=>{if(c.key==="Tab"){let _=[...i.querySelectorAll('a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])')].filter(G=>G.offsetParent!==null||G===document.activeElement);if(_.length===0)return;let D=_[0],O=_[_.length-1];if(document.activeElement===i){c.preventDefault(),(c.shiftKey?O:D)?.focus();return}!c.shiftKey&&document.activeElement===O?(c.preventDefault(),D?.focus()):c.shiftKey&&document.activeElement===D&&(c.preventDefault(),O?.focus());return}if(c.key!=="Escape"||c.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let W=i.querySelector("[data-conversation-content]");P.current&&W?.contains(document.activeElement)===!0||(c.preventDefault(),m())};return document.addEventListener("keydown",w),()=>{document.removeEventListener("keydown",w)}},[m]);function T(i){let c=C.current?.parentElement?.getBoundingClientRect().left??0;y(V(i-c,M()))}function H(i){i.button===0&&(i.preventDefault(),z.current=!0,S(!0),i.currentTarget.setPointerCapture(i.pointerId))}function A(i){z.current&&T(i.clientX)}function E(i){z.current&&(z.current=!1,S(!1),i.currentTarget.hasPointerCapture(i.pointerId)&&i.currentTarget.releasePointerCapture(i.pointerId),ie(I.current))}function N(i){let w;if(i.key==="ArrowRight"?w=I.current+24:i.key==="ArrowLeft"?w=I.current-24:i.key==="Home"?w=q:i.key==="End"&&(w=ee(M())),w===void 0)return;i.preventDefault();let c=V(w,M());y(c),ie(c)}return e.createElement(e.Fragment,null,e.createElement("div",{className:"ak-drawer-backdrop","aria-hidden":"true",onClick:m}),e.createElement("div",{ref:C,className:"ak-drawer","data-resizing":f||void 0,style:{width:x},role:"dialog","aria-modal":"true","aria-label":t,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},l),e.createElement("h2",{className:"ak-drawer-title"},t)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(p,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:m},e.createElement(s,{name:"close"})))),k,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":q,"aria-valuemax":Math.round(ee(M())),"aria-valuenow":Math.round(x),tabIndex:0,onPointerDown:H,onPointerMove:A,onPointerUp:E,onPointerCancel:E,onLostPointerCapture:E,onKeyDown:N})))}function Be({openView:t,renderSlot:l,SessionProvider:u,useSessions:m,useWorkspaces:k,useSessionStatus:C,useContextMenu:P}){let x=m(n=>n),y=k(n=>n),I=C(n=>n),{getTriggerProps:z}=P(),f=e.useSyncExternalStore(de.subscribe,de.getSnapshot),[S,M]=e.useState(Ce),[T,H]=e.useState(""),[A,E]=e.useState(null),[N,i]=e.useState(()=>Date.now()),[w,c]=e.useState(null),W=e.useRef(null),[_,D]=e.useState(null),O=e.useMemo(()=>xe(y,x,I,T),[y,x,I,T]),G=e.useMemo(()=>ye(O,S),[O,S]),oe=O.reduce((n,o)=>n+o.cards.length,0),Pe=x.phase==="ready"&&(y.phase==="ready"||y.state==="error"),He=f.sessionId===void 0?!1:I.get(f.sessionId)?.running??!1;e.useEffect(()=>{let n=window.setInterval(()=>i(Date.now()),6e4);return()=>window.clearInterval(n)},[]),e.useEffect(()=>()=>ae(),[]);let _e=f.sessionId===void 0?"":x.byId[f.sessionId]?.displayTitle??"Thread",je=f.sessionId===void 0?"Thread":ke(y,x,f.sessionId);function ue(n,o){let v=Se(S,n,o);v.every((g,$)=>g===S[$])||(M(v),Ie(v))}function ce(n,o){let v=S.indexOf(n),g=S[v+o];g!==void 0&&ue(n,g)}function Ve(n,o){W.current=o,c(o),D(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function pe(){W.current=null,c(null),D(null)}function Fe(n,o){if(W.current!==null){if(W.current===o){D(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",D(o)}}function Ke(n,o){n.preventDefault();let v=n.dataTransfer.getData("text/plain"),g=W.current??S.find($=>$===v)??null;pe(),g!==null&&g!==o&&ue(g,o)}function Ue(n){let o=n.session.displayTitle||"Untitled thread",v=Ne(n.session,n.status),g=De(n.session),$=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),me=g??$,Re=f.sessionId===n.session.id,fe=new Date(n.session.updatedAt),$e=Me(n.project),qe={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement(J,{...z(qe),key:n.session.id,className:"ak-card",isActive:Re,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:$e,activity:v===void 0?e.createElement("time",{dateTime:fe.toISOString(),title:fe.toLocaleString()},ze(n.session.updatedAt,N)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":v.tone},v.label),detail:me===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(s,{name:g===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:g??n.session.cwd},me)),onClick:()=>{n.archived||(Le(n.session.id)?E(null):E("Could not open this thread. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-kanban":""},e.createElement("div",{className:"ak-main",inert:f.reference!==void 0},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(s,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},oe)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(F,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:T,onChange:n=>H(n.currentTarget.value)})),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:()=>t("chat","")},e.createElement(s,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(s,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),U===void 0?null:e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>U?.()},e.createElement(s,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),A===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,A),e.createElement(p,{size:"xs",onClick:()=>E(null)},"Dismiss")),y.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,y.error?.message??"Project names are unavailable; showing folder names instead.")):null,Pe?oe===0&&T.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):oe===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",T.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(p,{size:"xs",className:"ak-toolbar-button",onClick:()=>H("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},G.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":w===n.id||void 0,"data-drop-target":_===n.id||void 0,"aria-label":n.title,onDragOver:o=>Fe(o,n.id),onDragLeave:o=>{let v=o.relatedTarget;v instanceof Node&&o.currentTarget.contains(v)||D(g=>g===n.id?null:g)},onDrop:o=>Ke(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>Ve(o,n.id),onDragEnd:pe,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),ce(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),ce(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(s,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(Ue))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),f.reference!==void 0&&f.sessionId!==void 0?e.createElement(Oe,{title:_e||"Thread",subtitle:je,running:He,close:ae},e.createElement(u,{session:f.reference},l("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let t=document.createElement("style");return t.dataset.dshKanban="",t.textContent=Ee,document.head.append(t),()=>t.remove()},"kanban: styles"),d.effect(()=>(X(),Y(),d.sessions.list.subscribe(Y)),"kanban: default view"),d.effect(()=>{let t=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(t),ae()}},"kanban: main takeover"),d.slots.inject("conversation.view",()=>d.slots.register({name:"conversation.view",id:K,order:5,label:"Board",children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},Be)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},We))}}}});})();
