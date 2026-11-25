"use strict";(()=>{var _=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],X=_.map(({id:r})=>r),q=360,Ue=1100,de=760,le="amirreza-kanban.columns",ue="amirreza-kanban.drawerWidth";function $e(r,e,t){return t?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&r.running===!0?"running":"idle"}function ce(r){let e=new Map;for(let t of r.items)for(let d of t.sessionIds)e.has(d)||e.set(d,t);return e}function pe(r,e){let t=e.get(r.id);return t!==void 0?t.title:r.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function me(r,e,t){let d=e.byId[t];return d===void 0?"Thread":pe(d,ce(r))}function fe(r,e,t,d){let u=new Set(r.archivedSessionIds),s=ce(r),f=Je(d),R=[];for(let g of e.ids){let p=e.byId[g];if(p===void 0||p.origin==="subagent"||p.blank&&(p.retainedBy.mainView??0)===0)continue;let T=pe(p,s),V=`${T} ${p.displayTitle} ${p.cwd??""}`.toLowerCase();if(!f.every(Q=>V.includes(Q)))continue;let F=t.get(g),P=u.has(g);R.push({session:p,status:F,column:$e(p,F,P),archived:P,project:T})}let J=new Map(_.map(({id:g})=>[g,[]]));for(let g of R)J.get(g.column)?.push(g);return _.map(g=>({...g,cards:(J.get(g.id)??[]).sort((p,T)=>T.session.updatedAt-p.session.updatedAt)}))}function qe(r){if(r===void 0||r.length!==_.length)return!1;let e=new Set(r);return e.size===_.length&&_.every(({id:t})=>e.has(t))}function Re(r){return qe(r)?[...r]:[...X]}function ge(r,e){let t=new Map(r.map(d=>[d.id,d]));return e.flatMap(d=>{let u=t.get(d);return u===void 0?[]:[u]})}function he(r,e,t){let d=r.indexOf(e),u=r.indexOf(t);if(d<0||u<0||d===u)return[...r];let s=[...r];s.splice(d,1);let f=s.indexOf(t);return s.splice(f,0,e),s}function be(){try{let r=G()?.getItem(le);if(r==null)return[...X];let e=JSON.parse(r);return Array.isArray(e)?Re(e.filter(t=>typeof t=="string")):[...X]}catch{return[...X]}}function we(r){try{G()?.setItem(le,JSON.stringify(r))}catch{}}function Y(r){return Math.max(q,Math.min(Ue,r*.96))}function K(r,e){let t=Y(e);return Math.round(Math.min(t,Math.max(q,r)))}function ke(r){try{let e=G()?.getItem(ue),t=e==null?Number.NaN:Number(e);return K(Number.isFinite(t)?t:de,r)}catch{return K(de,r)}}function ne(r){try{G()?.setItem(ue,String(Math.round(r)))}catch{}}function ve(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&r.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function xe(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function ye(r,e){let t=Math.max(0,Math.floor((e-r)/6e4));return t<1?"Now":t<60?`${t}m`:t<1440?`${Math.floor(t/60)}h`:`${Math.floor(t/1440)}d`}function Se(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],t=e.length>1?e.slice(0,2).map(u=>Array.from(u)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),d=0;for(let u of r)d=(d*31+(u.codePointAt(0)??0))%4;return{initials:t.toUpperCase(),tone:d}}function G(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function Je(r){return r.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Ce=`:root {
  --ak-border: var(--dsw-alias-border-l1, #e4e4e7);
  --ak-muted: var(--dsw-alias-label-secondary, #71717a);
  --ak-hover: var(--dsw-alias-interactive-bg-hover, rgb(0 0 0 / 5%));
  --ak-accent: var(--dsw-alias-brand-primary, #6d96dc);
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

.dsh-core-ui-button.ak-board-launcher {
  min-height: 26px;
  height: 26px;
  margin-inline-start: max(0px, calc(var(--dsh-frame-leading-clearance, 0px) - 20px));
  gap: 5px;
  padding: 0 8px;
  border-radius: 7px;
  color: var(--ak-muted);
  font-size: 12px;
}

.dsh-core-ui-button.ak-board-launcher:hover {
  color: inherit;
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
  max-width: 96vw;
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
    width: 100vw !important;
    max-width: none;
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(r){let e=r("react"),{createPortal:t}=r("react-dom"),d={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",expand:"M3 8V3h5 M12 3h5v5 M17 12v5h-5 M8 17H3v-5",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12"};function u({name:s,size:f=16}){return e.createElement("svg",{"aria-hidden":"true",width:f,height:f,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:d[s]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(s){let{Button:f,SearchInput:R,SidebarThreadCard:J}=s.coreUi,g;s.inject(["uiAnimations"],a=>{g=h=>a.uiAnimations.play("drawer",h)});let p,T,V=null,F={reference:void 0,sessionId:void 0},P=new Set,Q={getSnapshot:()=>F,subscribe(a){return P.add(a),()=>{P.delete(a)}}};function re(){F={reference:p,sessionId:T};for(let a of P)a()}function Z(){let a=V,h=p;V=null,p=void 0,T=void 0,re(),window.requestAnimationFrame(()=>{a?.isConnected&&a.focus(),h?.release()})}function Ie(a){if(T===a)return!0;let h=document.activeElement;V=h instanceof HTMLElement?h:null;let y;try{y=s.sessions.retain(a,{source:"kanban"})}catch(x){return console.error("[amirreza-ui-kanban] could not open the thread",x),!1}y.ready.catch(x=>{console.error("[amirreza-ui-kanban] opening the thread failed",x)});let M=p;return p=y,T=a,re(),M!==void 0&&window.requestAnimationFrame(()=>M.release()),!0}function Te(a){return e.createElement(e.Fragment,null,a.renderSlot("conversation.session",{view:"chat"}))}function Ne({renderFactorySlot:a,useSession:h,useConversation:y,useSessions:M,sessionId:x}){let N=h(z=>z),S=y(z=>z),v=M(z=>z.byId[x]?.blank),C=N?.blank??!0,E=N?.awaitingFirstTurn??!1,l=N?.running??!1,b=N?.promptAttempted??!1,B=N?.openState??"loading",A=(S?.activeTargets.size??0)>0||!C&&!E||l?"active":b?"engaging":"blank",O=A==="blank"&&B==="loading"&&v!==!0,L=A==="blank"&&(B==="open"||v===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},a("conversation.content",{variant:"embedded",phase:O?"settling":L?"hero":"active",hero:L},{slots:{views:Te}}))}function De({title:a,subtitle:h,running:y,openInChat:M,close:x,children:N}){let S=e.useRef(null),v=e.useRef(y),[C,E]=e.useState(()=>ke(window.innerWidth)),l=e.useRef(C),b=e.useRef(!1),[B,D]=e.useState(!1);v.current=y,l.current=C,e.useEffect(()=>{let i=()=>{E(w=>K(w,window.innerWidth))};return window.addEventListener("resize",i),()=>window.removeEventListener("resize",i)},[]),e.useLayoutEffect(()=>{let i=S.current;if(i===null)return;i.focus({preventScroll:!0}),g?.(i);let w=c=>{if(c.key==="Tab"){let I=[...i.querySelectorAll('a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), select:not([disabled]), [contenteditable="true"], [tabindex]:not([tabindex="-1"])')].filter(j=>j.offsetParent!==null||j===document.activeElement);if(I.length===0)return;let W=I[0],U=I[I.length-1];if(document.activeElement===i){c.preventDefault(),(c.shiftKey?U:W)?.focus();return}!c.shiftKey&&document.activeElement===U?(c.preventDefault(),W?.focus()):c.shiftKey&&document.activeElement===W&&(c.preventDefault(),U?.focus());return}if(c.key!=="Escape"||c.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let ee=i.querySelector("[data-conversation-content]");v.current&&ee?.contains(document.activeElement)===!0||(c.preventDefault(),x())};return document.addEventListener("keydown",w),()=>{document.removeEventListener("keydown",w)}},[x]);function A(i){E(K(window.innerWidth-i,window.innerWidth))}function O(i){i.button===0&&(i.preventDefault(),b.current=!0,D(!0),i.currentTarget.setPointerCapture(i.pointerId))}function L(i){b.current&&A(i.clientX)}function H(i){b.current&&(b.current=!1,D(!1),i.currentTarget.hasPointerCapture(i.pointerId)&&i.currentTarget.releasePointerCapture(i.pointerId),ne(l.current))}function z(i){let w;if(i.key==="ArrowLeft"?w=l.current+24:i.key==="ArrowRight"?w=l.current-24:i.key==="Home"?w=Y(window.innerWidth):i.key==="End"&&(w=q),w===void 0)return;i.preventDefault();let c=K(w,window.innerWidth);E(c),ne(c)}return e.createElement(e.Fragment,null,e.createElement("div",{className:"ak-drawer-backdrop","aria-hidden":"true",onClick:x}),e.createElement("div",{ref:S,className:"ak-drawer","data-resizing":B||void 0,style:{width:C},role:"dialog","aria-modal":"true","aria-label":a,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},h),e.createElement("h2",{className:"ak-drawer-title"},a)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(f,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Open thread in the full chat",title:"Open in full chat",onClick:M},e.createElement(u,{name:"expand"})),e.createElement(f,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:x},e.createElement(u,{name:"close"})))),N,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":q,"aria-valuemax":Math.round(Y(window.innerWidth)),"aria-valuenow":Math.round(C),tabIndex:0,onPointerDown:O,onPointerMove:L,onPointerUp:H,onPointerCancel:H,onLostPointerCapture:H,onKeyDown:z})))}function ze({renderSlot:a,SessionProvider:h,useSessions:y,useWorkspaces:M,useSessionStatus:x,useContextMenu:N}){let S=y(n=>n),v=M(n=>n),C=x(n=>n),{getTriggerProps:E}=N(),l=e.useSyncExternalStore(Q.subscribe,Q.getSnapshot),[b,B]=e.useState(be),[D,A]=e.useState(""),[O,L]=e.useState(null),[H,z]=e.useState(()=>Date.now()),[i,w]=e.useState(null),c=e.useRef(null),[ee,I]=e.useState(null),W=e.useMemo(()=>fe(v,S,C,D),[v,S,C,D]),U=e.useMemo(()=>ge(W,b),[W,b]),j=W.reduce((n,o)=>n+o.cards.length,0),Ee=S.phase==="ready"&&(v.phase==="ready"||v.state==="error"),Ae=l.sessionId===void 0?!1:C.get(l.sessionId)?.running??!1;e.useEffect(()=>{let n=window.setInterval(()=>z(Date.now()),6e4);return()=>window.clearInterval(n)},[]),e.useEffect(()=>()=>Z(),[]);let We=l.sessionId===void 0?"":S.byId[l.sessionId]?.displayTitle??"Thread",Pe=l.sessionId===void 0?"Thread":me(v,S,l.sessionId);function te(n,o){let k=he(b,n,o);k.every((m,$)=>m===b[$])||(B(k),we(k))}function ae(n,o){let k=b.indexOf(n),m=b[k+o];m!==void 0&&te(n,m)}function Be(n,o){c.current=o,w(o),I(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function oe(){c.current=null,w(null),I(null)}function Oe(n,o){if(c.current!==null){if(c.current===o){I(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",I(o)}}function He(n,o){n.preventDefault();let k=n.dataTransfer.getData("text/plain"),m=c.current??b.find($=>$===k)??null;oe(),m!==null&&m!==o&&te(m,o)}function je(){l.sessionId!==void 0&&s.uiWorkspace.openSession(l.sessionId)}function _e(n){let o=n.session.displayTitle||"Untitled thread",k=ve(n.session,n.status),m=xe(n.session),$=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ie=m??$,Ke=l.sessionId===n.session.id,se=new Date(n.session.updatedAt),Ve=Se(n.project),Fe={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement(J,{...E(Fe),key:n.session.id,className:"ak-card",isActive:Ke,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:Ve,activity:k===void 0?e.createElement("time",{dateTime:se.toISOString(),title:se.toLocaleString()},ye(n.session.updatedAt,H)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":k.tone},k.label),detail:ie===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(u,{name:m===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:m??n.session.cwd},ie)),onClick:()=>{n.archived||(Ie(n.session.id)?L(null):L("Could not open this thread. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-kanban":"",inert:l.reference!==void 0},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(u,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},j)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(R,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:D,onChange:n=>A(n.currentTarget.value)})),e.createElement(f,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:()=>{if(l.sessionId!==void 0){s.uiWorkspace.openSession(l.sessionId);return}s.layout.selectPanel(null)}},e.createElement(u,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(f,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>s.layout.toggleSidebar()},e.createElement(u,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation"))),O===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,O),e.createElement(f,{size:"xs",onClick:()=>L(null)},"Dismiss")),v.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,v.error?.message??"Project names are unavailable; showing folder names instead.")):null,Ee?j===0&&D.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):j===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",D.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(f,{size:"xs",className:"ak-toolbar-button",onClick:()=>A("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},U.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":i===n.id||void 0,"data-drop-target":ee===n.id||void 0,"aria-label":n.title,onDragOver:o=>Oe(o,n.id),onDragLeave:o=>{let k=o.relatedTarget;k instanceof Node&&o.currentTarget.contains(k)||I(m=>m===n.id?null:m)},onDrop:o=>He(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>Be(o,n.id),onDragEnd:oe,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),ae(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),ae(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(u,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(_e))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026"),l.reference!==void 0&&l.sessionId!==void 0?t(e.createElement(De,{title:We||"Thread",subtitle:Pe,running:Ae,openInChat:je,close:Z},e.createElement(h,{session:l.reference},a("amirreza-kanban.drawer",{}))),document.body):null)}function Me(){return e.createElement(f,{size:"xs",className:"ak-board-launcher","aria-label":"Open kanban board",title:"Open kanban board",onClick:()=>s.layout.selectPanel("kanban")},e.createElement(u,{name:"board"}),e.createElement("span",null,"Board"))}function Le({size:a}){return e.createElement(u,{name:"board",size:a})}s.effect(()=>{let a=document.createElement("style");return a.dataset.dshKanban="",a.textContent=Ce,document.head.append(a),()=>a.remove()},"kanban: styles"),s.effect(()=>{let a=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&s.layout.toggleSidebar()},0);return()=>{window.clearTimeout(a),Z()}},"kanban: main takeover"),s.slots.inject("main",()=>{let a=s.slots.register({name:"main",key:"kanban",children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},ze);try{s.layout.selectPanel("kanban")}catch(h){console.error("[amirreza-ui-kanban] could not select the board",h)}return a}),s.slots.inject("amirreza-kanban.drawer",()=>s.slots.register({name:"amirreza-kanban.drawer"},Ne)),s.slots.inject("conversation.header.leading",()=>s.slots.register({name:"conversation.header.leading"},Me)),s.slots.inject("sidebar.panellist",()=>s.slots.register({name:"sidebar.panellist",id:"kanban",order:-10,label:"Board"},Le))}}}});})();
