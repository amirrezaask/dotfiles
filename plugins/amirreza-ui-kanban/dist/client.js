"use strict";(()=>{var W=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],X=W.map(({id:t})=>t),$=360,pn=1100,xe=760,ye="amirreza-kanban.columns",Se="amirreza-kanban.drawerWidth";function mn(t,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&t.running===!0?"running":"idle"}function Ce(t){let e=new Map;for(let a of t.items)for(let i of a.sessionIds)e.has(i)||e.set(i,a);return e}function Ne(t,e){let a=e.get(t.id);return a!==void 0?a.title:t.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function ie(t,e,a){let i=e.byId[a];return i===void 0?"Thread":Ne(i,Ce(t))}function Te(t,e,a,i){let d=new Set(t.archivedSessionIds),u=Ce(t),O=hn(i),q=[];for(let p of e.ids){let m=e.byId[p];if(m===void 0||m.origin==="subagent"||m.blank&&(m.retainedBy.mainView??0)===0)continue;let N=Ne(m,u),j=`${N} ${m.displayTitle} ${m.cwd??""}`.toLowerCase();if(!O.every(R=>j.includes(R)))continue;let _=a.get(p),L=d.has(p);q.push({session:m,status:_,column:mn(m,_,L),archived:L,project:N})}let H=new Map(W.map(({id:p})=>[p,[]]));for(let p of q)H.get(p.column)?.push(p);return W.map(p=>({...p,cards:(H.get(p.id)??[]).sort((m,N)=>N.session.updatedAt-m.session.updatedAt)}))}function fn(t){if(t===void 0||t.length!==W.length)return!1;let e=new Set(t);return e.size===W.length&&W.every(({id:a})=>e.has(a))}function gn(t){return fn(t)?[...t]:[...X]}function Me(t,e){let a=new Map(t.map(i=>[i.id,i]));return e.flatMap(i=>{let d=a.get(i);return d===void 0?[]:[d]})}function ze(t,e,a){let i=t.indexOf(e),d=t.indexOf(a);if(i<0||d<0||i===d)return[...t];let u=[...t];u.splice(i,1);let O=u.indexOf(a);return u.splice(O,0,e),u}function De(){try{let t=G()?.getItem(ye);if(t==null)return[...X];let e=JSON.parse(t);return Array.isArray(e)?gn(e.filter(a=>typeof a=="string")):[...X]}catch{return[...X]}}function Ie(t){try{G()?.setItem(ye,JSON.stringify(t))}catch{}}function Y(t){return Math.max($,Math.min(pn,t*.96))}function P(t,e){let a=Y(e);return Math.round(Math.min(a,Math.max($,t)))}function Le(t){try{let e=G()?.getItem(Se),a=e==null?Number.NaN:Number(e);return P(Number.isFinite(a)?a:xe,t)}catch{return P(xe,t)}}function se(t){try{G()?.setItem(Se,String(Math.round(t)))}catch{}}function Ee(t,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&t.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Ae(t){return t.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===t.cwd)?.worktree.branch}function Be(t,e){let a=Math.max(0,Math.floor((e-t)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function We(t){let e=t.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),i=0;for(let d of t)i=(i*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:i}}function G(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function hn(t){return t.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Pe=`:root {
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(t){let e=t("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function i({name:d,size:u=16}){return e.createElement("svg",{"aria-hidden":"true",width:u,height:u,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(d){let{Button:u,SearchInput:O,SidebarThreadCard:q}=d.coreUi,H;d.inject(["uiAnimations"],r=>{H=w=>r.uiAnimations.play("drawer-left",w)});let p;d.inject(["sidebarRight"],r=>{p=()=>r.sidebarRight.toggleExpanded()});let m,N,j=null,_={reference:void 0,sessionId:void 0},L=new Set,R={getSnapshot:()=>_,subscribe(r){return L.add(r),()=>{L.delete(r)}}},Z="board",ee=new Set,de={getSnapshot:()=>Z,subscribe(r){return ee.add(r),()=>{ee.delete(r)}}};function ne(r){if(Z!==r){Z=r;for(let w of ee)w()}}function le(){_={reference:m,sessionId:N};for(let r of L)r()}function J(){let r=j,w=m;j=null,m=void 0,N=void 0,le(),window.requestAnimationFrame(()=>{r?.isConnected&&r.focus(),w?.release()})}function Oe(r){if(N===r)return!0;let w=document.activeElement;j=w instanceof HTMLElement?w:null;let C;try{C=d.sessions.retain(r,{source:"kanban"})}catch(T){return console.error("[amirreza-ui-kanban] could not open the thread",T),!1}C.ready.catch(T=>{console.error("[amirreza-ui-kanban] opening the thread failed",T)});let l=m;return m=C,N=r,le(),l!==void 0&&window.requestAnimationFrame(()=>l.release()),d.uiWorkspace.openSession(r),!0}function ue(r){return e.createElement(e.Fragment,null,r.renderSlot("conversation.session",{view:"chat"}))}function He({renderFactorySlot:r,useSession:w,useConversation:C,useSessions:l,sessionId:T}){let x=w(h=>h),E=C(h=>h),M=l(h=>h.byId[T]?.blank),I=x?.blank??!0,D=x?.awaitingFirstTurn??!1,f=x?.running??!1,y=x?.promptAttempted??!1,z=x?.openState??"loading",A=(E?.activeTargets.size??0)>0||!I&&!D||f?"active":y?"engaging":"blank",F=A==="blank"&&z==="loading"&&M!==!0,B=A==="blank"&&(z==="open"||M===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},r("conversation.content",{variant:"embedded",phase:F?"settling":B?"hero":"active",hero:B},{slots:{views:ue}}))}function je({title:r,subtitle:w,running:C,close:l,children:T}){let x=e.useRef(null),E=e.useRef(C),[M,I]=e.useState(()=>Le(window.innerWidth)),D=e.useRef(M),f=e.useRef(!1),[y,z]=e.useState(!1);E.current=C,D.current=M;function v(){return x.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let s=()=>{I(c=>P(c,v()))};return window.addEventListener("resize",s),()=>window.removeEventListener("resize",s)},[]),e.useLayoutEffect(()=>{let s=x.current;if(s===null)return;s.focus({preventScroll:!0}),H?.(s);let c=S=>{if(S.key!=="Escape"||S.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let Q=s.querySelector("[data-conversation-content]");E.current&&Q?.contains(document.activeElement)===!0||(S.preventDefault(),l())};return document.addEventListener("keydown",c),()=>{document.removeEventListener("keydown",c)}},[l]);function A(s){let S=x.current?.parentElement?.getBoundingClientRect().left??0;I(P(s-S,v()))}function F(s){s.button===0&&(s.preventDefault(),f.current=!0,z(!0),s.currentTarget.setPointerCapture(s.pointerId))}function B(s){f.current&&A(s.clientX)}function g(s){f.current&&(f.current=!1,z(!1),s.currentTarget.hasPointerCapture(s.pointerId)&&s.currentTarget.releasePointerCapture(s.pointerId),se(D.current))}function h(s){let c;if(s.key==="ArrowRight"?c=D.current+24:s.key==="ArrowLeft"?c=D.current-24:s.key==="Home"?c=$:s.key==="End"&&(c=Y(v())),c===void 0)return;s.preventDefault();let S=P(c,v());I(S),se(S)}return e.createElement("div",{ref:x,className:"ak-drawer","data-resizing":y||void 0,style:{width:M},role:"dialog","aria-modal":"false","aria-label":r,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},w),e.createElement("h2",{className:"ak-drawer-title"},r)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(u,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:l},e.createElement(i,{name:"close"})))),T,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":$,"aria-valuemax":Math.round(Y(v())),"aria-valuenow":Math.round(M),tabIndex:0,onPointerDown:F,onPointerMove:B,onPointerUp:g,onPointerCancel:g,onLostPointerCapture:g,onKeyDown:h}))}function _e({renderSlot:r,renderFactorySlot:w,SessionProvider:C,sessionId:l,useSession:T,useConversation:x,useSessions:E,useWorkspaces:M,useSessionStatus:I,useContextMenu:D}){let f=E(n=>n),y=M(n=>n),z=I(n=>n),v=T(n=>n),A=x(n=>n),{getTriggerProps:F}=D(),B=e.useSyncExternalStore(de.subscribe,de.getSnapshot),g=e.useSyncExternalStore(R.subscribe,R.getSnapshot),[h,s]=e.useState(De),[c,S]=e.useState(""),[Q,te]=e.useState(null),[Fe,Ue]=e.useState(()=>Date.now()),[Ve,ce]=e.useState(null),U=e.useRef(null),[Ke,V]=e.useState(null),re=e.useMemo(()=>Te(y,f,z,c),[y,f,z,c]),$e=e.useMemo(()=>Me(re,h),[re,h]),ae=re.reduce((n,o)=>n+o.cards.length,0),qe=f.phase==="ready"&&(y.phase==="ready"||y.state==="error"),pe=l===void 0?void 0:f.byId[l]?.blank,Re=v?.blank??!0,Je=v?.running??!1,me=(A?.activeTargets.size??0)>0||!Re&&!(v?.awaitingFirstTurn??!1)||Je?"active":v?.promptAttempted?"engaging":"blank",Qe=me==="blank"&&(v?.openState??"cold")==="loading"&&pe!==!0,fe=l===void 0||me==="blank"&&((v?.openState??"cold")==="open"||pe===!0),Xe=Qe?"settling":fe?"hero":"active",Ye=l===void 0?"New thread":f.byId[l]?.displayTitle??"Thread",Ge=l===void 0?"Conversation":ie(y,f,l),Ze=g.sessionId===void 0?!1:z.get(g.sessionId)?.running??!1,ge=e.useRef(l),oe=e.useRef(void 0);e.useEffect(()=>{ge.current!==l&&(ge.current=l,oe.current=l);let n=oe.current;if(n===void 0||n!==l)return;let o=f.byId[n];o!==void 0&&(oe.current=void 0,o.blank&&(J(),ne("chat")))},[l,f]),e.useEffect(()=>{let n=window.setInterval(()=>Ue(Date.now()),6e4);return()=>window.clearInterval(n)},[]);let en=g.sessionId===void 0?"":f.byId[g.sessionId]?.displayTitle??"Thread",nn=g.sessionId===void 0?"Thread":ie(y,f,g.sessionId);function he(n,o){let k=ze(h,n,o);k.every((b,K)=>b===h[K])||(s(k),Ie(k))}function be(n,o){let k=h.indexOf(n),b=h[k+o];b!==void 0&&he(n,b)}function tn(n,o){U.current=o,ce(o),V(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function we(){U.current=null,ce(null),V(null)}function rn(n,o){if(U.current!==null){if(U.current===o){V(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",V(o)}}function an(n,o){n.preventDefault();let k=n.dataTransfer.getData("text/plain"),b=U.current??h.find(K=>K===k)??null;we(),b!==null&&b!==o&&he(b,o)}function on(){J(),ne("chat")}function sn(){ne("board")}function dn(n){let o=n.session.displayTitle||"Untitled thread",k=Ee(n.session,n.status),b=Ae(n.session),K=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ke=b??K,ln=g.sessionId===n.session.id,ve=new Date(n.session.updatedAt),un=We(n.project),cn={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement(q,{...F(cn),key:n.session.id,className:"ak-card",isActive:ln,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:un,activity:k===void 0?e.createElement("time",{dateTime:ve.toISOString(),title:ve.toLocaleString()},Be(n.session.updatedAt,Fe)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":k.tone},k.label),detail:ke===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(i,{name:b===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:b??n.session.cwd},ke)),onClick:()=>{n.archived||(Oe(n.session.id)?te(null):te("Could not open this thread. Try again."))}})}return B==="chat"?e.createElement("div",{className:"ak-root"},e.createElement("div",{className:"ak-chat"},e.createElement("header",{className:"ak-chat-header"},e.createElement("div",{className:"ak-chat-heading"},e.createElement("span",{className:"ak-chat-eyebrow"},Ge),e.createElement("h1",{className:"ak-chat-title"},Ye)),e.createElement("div",{className:"ak-chat-actions"},e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the board",onClick:sn},e.createElement(i,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board")),l===void 0||p===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>p?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail")))),e.createElement("div",{className:"ak-chat-body"},w("conversation.content",{variant:"main",phase:Xe,hero:fe},{slots:{views:ue}})))):e.createElement("div",{className:"ak-root","data-amirreza-kanban":""},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(i,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},ae)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(O,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:c,onChange:n=>S(n.currentTarget.value)})),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:on},e.createElement(i,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(i,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),l===void 0||p===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>p?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),Q===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,Q),e.createElement(u,{size:"xs",onClick:()=>te(null)},"Dismiss")),y.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,y.error?.message??"Project names are unavailable; showing folder names instead.")):null,qe?ae===0&&c.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):ae===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",c.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(u,{size:"xs",className:"ak-toolbar-button",onClick:()=>S("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},$e.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":Ve===n.id||void 0,"data-drop-target":Ke===n.id||void 0,"aria-label":n.title,onDragOver:o=>rn(o,n.id),onDragLeave:o=>{let k=o.relatedTarget;k instanceof Node&&o.currentTarget.contains(k)||V(b=>b===n.id?null:b)},onDrop:o=>an(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>tn(o,n.id),onDragEnd:we,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),be(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),be(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(i,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(dn))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),g.reference!==void 0&&g.sessionId!==void 0?e.createElement(je,{title:en||"Thread",subtitle:nn,running:Ze,close:J},e.createElement(C,{session:g.reference},r("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let r=document.createElement("style");return r.dataset.dshKanban="",r.textContent=Pe,document.head.append(r),()=>r.remove()},"kanban: styles"),d.effect(()=>{let r=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(r),J()}},"kanban: main takeover"),d.slots.inject("main.conversation",()=>d.slots.register({name:"main.conversation",priority:-1,children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},_e)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},He))}}}});})();
