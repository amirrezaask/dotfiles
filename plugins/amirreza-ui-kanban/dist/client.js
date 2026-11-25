"use strict";(()=>{var W=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],X=W.map(({id:t})=>t),R=360,mn=1100,ye=760,Se="amirreza-kanban.columns",Ce="amirreza-kanban.drawerWidth";function fn(t,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&t.running===!0?"running":"idle"}function Ne(t){let e=new Map;for(let a of t.items)for(let i of a.sessionIds)e.has(i)||e.set(i,a);return e}function Te(t,e){let a=e.get(t.id);return a!==void 0?a.title:t.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function se(t,e,a){let i=e.byId[a];return i===void 0?"Thread":Te(i,Ne(t))}function Me(t,e,a,i){let d=new Set(t.archivedSessionIds),u=Ne(t),O=bn(i),$=[];for(let f of e.ids){let g=e.byId[f];if(g===void 0||g.origin==="subagent"||g.blank&&(g.retainedBy.mainView??0)===0)continue;let N=Te(g,u),j=`${N} ${g.displayTitle} ${g.cwd??""}`.toLowerCase();if(!O.every(q=>j.includes(q)))continue;let _=a.get(f),L=d.has(f);$.push({session:g,status:_,column:fn(g,_,L),archived:L,project:N})}let H=new Map(W.map(({id:f})=>[f,[]]));for(let f of $)H.get(f.column)?.push(f);return W.map(f=>({...f,cards:(H.get(f.id)??[]).sort((g,N)=>N.session.updatedAt-g.session.updatedAt)}))}function gn(t){if(t===void 0||t.length!==W.length)return!1;let e=new Set(t);return e.size===W.length&&W.every(({id:a})=>e.has(a))}function hn(t){return gn(t)?[...t]:[...X]}function ze(t,e){let a=new Map(t.map(i=>[i.id,i]));return e.flatMap(i=>{let d=a.get(i);return d===void 0?[]:[d]})}function De(t,e,a){let i=t.indexOf(e),d=t.indexOf(a);if(i<0||d<0||i===d)return[...t];let u=[...t];u.splice(i,1);let O=u.indexOf(a);return u.splice(O,0,e),u}function Ie(){try{let t=G()?.getItem(Se);if(t==null)return[...X];let e=JSON.parse(t);return Array.isArray(e)?hn(e.filter(a=>typeof a=="string")):[...X]}catch{return[...X]}}function Le(t){try{G()?.setItem(Se,JSON.stringify(t))}catch{}}function Y(t){return Math.max(R,Math.min(mn,t*.96))}function P(t,e){let a=Y(e);return Math.round(Math.min(a,Math.max(R,t)))}function Ee(t){try{let e=G()?.getItem(Ce),a=e==null?Number.NaN:Number(e);return P(Number.isFinite(a)?a:ye,t)}catch{return P(ye,t)}}function de(t){try{G()?.setItem(Ce,String(Math.round(t)))}catch{}}function Ae(t,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&t.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Be(t){return t.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===t.cwd)?.worktree.branch}function We(t,e){let a=Math.max(0,Math.floor((e-t)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function Pe(t){let e=t.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),i=0;for(let d of t)i=(i*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:i}}function G(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function bn(t){return t.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Oe=`:root {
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
  background: transparent;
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(t){let e=t("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function i({name:d,size:u=16}){return e.createElement("svg",{"aria-hidden":"true",width:u,height:u,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(d){let{Button:u,SearchInput:O,SidebarThreadCard:$}=d.coreUi,H;d.inject(["uiAnimations"],r=>{H=k=>r.uiAnimations.play("drawer-left",k)});let f;d.inject(["sidebarRight"],r=>{f=()=>r.sidebarRight.toggleExpanded()});let g,N,j=null,_={reference:void 0,sessionId:void 0},L=new Set,q={getSnapshot:()=>_,subscribe(r){return L.add(r),()=>{L.delete(r)}}},Z="board",ee=new Set,le={getSnapshot:()=>Z,subscribe(r){return ee.add(r),()=>{ee.delete(r)}}};function ne(r){if(Z!==r){Z=r;for(let k of ee)k()}}function ue(){_={reference:g,sessionId:N};for(let r of L)r()}function J(){let r=j,k=g;j=null,g=void 0,N=void 0,ue(),window.requestAnimationFrame(()=>{r?.isConnected&&r.focus(),k?.release()})}function He(r){if(N===r)return!0;let k=document.activeElement;j=k instanceof HTMLElement?k:null;let C;try{C=d.sessions.retain(r,{source:"kanban"})}catch(T){return console.error("[amirreza-ui-kanban] could not open the thread",T),!1}C.ready.catch(T=>{console.error("[amirreza-ui-kanban] opening the thread failed",T)});let l=g;return g=C,N=r,ue(),l!==void 0&&window.requestAnimationFrame(()=>l.release()),d.uiWorkspace.openSession(r),!0}function ce(r){return e.createElement(e.Fragment,null,r.renderSlot("conversation.session",{view:"chat"}))}function je({renderFactorySlot:r,useSession:k,useConversation:C,useSessions:l,sessionId:T}){let x=k(w=>w),E=C(w=>w),M=l(w=>w.byId[T]?.blank),I=x?.blank??!0,D=x?.awaitingFirstTurn??!1,c=x?.running??!1,y=x?.promptAttempted??!1,z=x?.openState??"loading",A=(E?.activeTargets.size??0)>0||!I&&!D||c?"active":y?"engaging":"blank",F=A==="blank"&&z==="loading"&&M!==!0,B=A==="blank"&&(z==="open"||M===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},r("conversation.content",{variant:"embedded",phase:F?"settling":B?"hero":"active",hero:B},{slots:{views:ce}}))}function _e({title:r,subtitle:k,running:C,close:l,children:T}){let x=e.useRef(null),E=e.useRef(C),[M,I]=e.useState(()=>Ee(window.innerWidth)),D=e.useRef(M),c=e.useRef(!1),[y,z]=e.useState(!1);E.current=C,D.current=M;function v(){return x.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let s=()=>{I(p=>P(p,v()))};return window.addEventListener("resize",s),()=>window.removeEventListener("resize",s)},[]),e.useLayoutEffect(()=>{let s=x.current;if(s===null)return;s.focus({preventScroll:!0}),H?.(s);let p=S=>{if(S.key!=="Escape"||S.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let Q=s.querySelector("[data-conversation-content]");E.current&&Q?.contains(document.activeElement)===!0||(S.preventDefault(),l())};return document.addEventListener("keydown",p),()=>{document.removeEventListener("keydown",p)}},[l]);function A(s){let S=x.current?.parentElement?.getBoundingClientRect().left??0;I(P(s-S,v()))}function F(s){s.button===0&&(s.preventDefault(),c.current=!0,z(!0),s.currentTarget.setPointerCapture(s.pointerId))}function B(s){c.current&&A(s.clientX)}function b(s){c.current&&(c.current=!1,z(!1),s.currentTarget.hasPointerCapture(s.pointerId)&&s.currentTarget.releasePointerCapture(s.pointerId),de(D.current))}function w(s){let p;if(s.key==="ArrowRight"?p=D.current+24:s.key==="ArrowLeft"?p=D.current-24:s.key==="Home"?p=R:s.key==="End"&&(p=Y(v())),p===void 0)return;s.preventDefault();let S=P(p,v());I(S),de(S)}return e.createElement("div",{ref:x,className:"ak-drawer","data-resizing":y||void 0,style:{width:M},role:"dialog","aria-modal":"false","aria-label":r,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},k),e.createElement("h2",{className:"ak-drawer-title"},r)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(u,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:l},e.createElement(i,{name:"close"})))),T,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":R,"aria-valuemax":Math.round(Y(v())),"aria-valuenow":Math.round(M),tabIndex:0,onPointerDown:F,onPointerMove:B,onPointerUp:b,onPointerCancel:b,onLostPointerCapture:b,onKeyDown:w}))}function Fe({renderSlot:r,renderFactorySlot:k,SessionProvider:C,sessionId:l,useSession:T,useConversation:x,useSessions:E,useWorkspaces:M,useSessionStatus:I,useContextMenu:D}){let c=E(n=>n),y=M(n=>n),z=I(n=>n),v=T(n=>n),A=x(n=>n),{getTriggerProps:F}=D(),B=e.useSyncExternalStore(le.subscribe,le.getSnapshot),b=e.useSyncExternalStore(q.subscribe,q.getSnapshot),[w,s]=e.useState(Ie),[p,S]=e.useState(""),[Q,te]=e.useState(null),[Ue,Ve]=e.useState(()=>Date.now()),[Ke,pe]=e.useState(null),U=e.useRef(null),[Re,V]=e.useState(null),re=e.useMemo(()=>Me(y,c,z,p),[y,c,z,p]),$e=e.useMemo(()=>ze(re,w),[re,w]),ae=re.reduce((n,o)=>n+o.cards.length,0),qe=c.phase==="ready"&&(y.phase==="ready"||y.state==="error"),me=l===void 0?void 0:c.byId[l]?.blank,Je=v?.blank??!0,Qe=v?.running??!1,fe=(A?.activeTargets.size??0)>0||!Je&&!(v?.awaitingFirstTurn??!1)||Qe?"active":v?.promptAttempted?"engaging":"blank",Xe=fe==="blank"&&(v?.openState??"cold")==="loading"&&me!==!0,ge=l===void 0||fe==="blank"&&((v?.openState??"cold")==="open"||me===!0),Ye=Xe?"settling":ge?"hero":"active",Ge=l===void 0?"New thread":c.byId[l]?.displayTitle??"Thread",Ze=l===void 0?"Conversation":se(y,c,l),en=b.sessionId===void 0?!1:z.get(b.sessionId)?.running??!1,oe=e.useRef(l),he=e.useRef(!1),ie=e.useRef(void 0);e.useEffect(()=>{if(oe.current!==l){let h=oe.current,m=h===void 0?void 0:c.byId[h];he.current=m!==void 0&&m.blank===!1,oe.current=l,ie.current=l}let n=ie.current;if(n===void 0||n!==l)return;let o=c.byId[n];o!==void 0&&(ie.current=void 0,o.blank&&he.current&&(J(),ne("chat")))},[l,c]),e.useEffect(()=>{let n=window.setInterval(()=>Ve(Date.now()),6e4);return()=>window.clearInterval(n)},[]);let nn=b.sessionId===void 0?"":c.byId[b.sessionId]?.displayTitle??"Thread",tn=b.sessionId===void 0?"Thread":se(y,c,b.sessionId);function be(n,o){let h=De(w,n,o);h.every((m,K)=>m===w[K])||(s(h),Le(h))}function we(n,o){let h=w.indexOf(n),m=w[h+o];m!==void 0&&be(n,m)}function rn(n,o){U.current=o,pe(o),V(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function ke(){U.current=null,pe(null),V(null)}function an(n,o){if(U.current!==null){if(U.current===o){V(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",V(o)}}function on(n,o){n.preventDefault();let h=n.dataTransfer.getData("text/plain"),m=U.current??w.find(K=>K===h)??null;ke(),m!==null&&m!==o&&be(m,o)}function sn(){J(),ne("chat")}function dn(){ne("board")}function ln(n){let o=n.session.displayTitle||"Untitled thread",h=Ae(n.session,n.status),m=Be(n.session),K=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ve=m??K,un=b.sessionId===n.session.id,xe=new Date(n.session.updatedAt),cn=Pe(n.project),pn={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement($,{...F(pn),key:n.session.id,className:"ak-card",isActive:un,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:cn,activity:h===void 0?e.createElement("time",{dateTime:xe.toISOString(),title:xe.toLocaleString()},We(n.session.updatedAt,Ue)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":h.tone},h.label),detail:ve===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(i,{name:m===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:m??n.session.cwd},ve)),onClick:()=>{n.archived||(He(n.session.id)?te(null):te("Could not open this thread. Try again."))}})}return B==="chat"?e.createElement("div",{className:"ak-root"},e.createElement("div",{className:"ak-chat"},e.createElement("header",{className:"ak-chat-header"},e.createElement("div",{className:"ak-chat-heading"},e.createElement("span",{className:"ak-chat-eyebrow"},Ze),e.createElement("h1",{className:"ak-chat-title"},Ge)),e.createElement("div",{className:"ak-chat-actions"},e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the board",onClick:dn},e.createElement(i,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board")),l===void 0||f===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>f?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail")))),e.createElement("div",{className:"ak-chat-body"},k("conversation.content",{variant:"main",phase:Ye,hero:ge},{slots:{views:ce}})))):e.createElement("div",{className:"ak-root","data-amirreza-kanban":""},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(i,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},ae)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(O,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:p,onChange:n=>S(n.currentTarget.value)})),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:sn},e.createElement(i,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(i,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),l===void 0||f===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>f?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),Q===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,Q),e.createElement(u,{size:"xs",onClick:()=>te(null)},"Dismiss")),y.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,y.error?.message??"Project names are unavailable; showing folder names instead.")):null,qe?ae===0&&p.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):ae===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",p.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(u,{size:"xs",className:"ak-toolbar-button",onClick:()=>S("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},$e.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":Ke===n.id||void 0,"data-drop-target":Re===n.id||void 0,"aria-label":n.title,onDragOver:o=>an(o,n.id),onDragLeave:o=>{let h=o.relatedTarget;h instanceof Node&&o.currentTarget.contains(h)||V(m=>m===n.id?null:m)},onDrop:o=>on(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>rn(o,n.id),onDragEnd:ke,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),we(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),we(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(i,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(ln))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),b.reference!==void 0&&b.sessionId!==void 0?e.createElement(_e,{title:nn||"Thread",subtitle:tn,running:en,close:J},e.createElement(C,{session:b.reference},r("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let r=document.createElement("style");return r.dataset.dshKanban="",r.textContent=Oe,document.head.append(r),()=>r.remove()},"kanban: styles"),d.effect(()=>{let r=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(r),J()}},"kanban: main takeover"),d.slots.inject("main.conversation",()=>d.slots.register({name:"main.conversation",priority:-1,children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},Fe)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},je))}}}});})();
