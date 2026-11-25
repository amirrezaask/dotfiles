"use strict";(()=>{var O=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],G=O.map(({id:t})=>t),R=360,mn=1100,ye=760,Se="amirreza-kanban.columns",Ce="amirreza-kanban.drawerWidth";function fn(t,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&t.running===!0?"running":"idle"}function Ne(t){let e=new Map;for(let a of t.items)for(let i of a.sessionIds)e.has(i)||e.set(i,a);return e}function Te(t,e){let a=e.get(t.id);return a!==void 0?a.title:t.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function de(t,e,a){let i=e.byId[a];return i===void 0?"Thread":Te(i,Ne(t))}function Me(t,e,a,i){let d=new Set(t.archivedSessionIds),u=Ne(t),j=bn(i),J=[];for(let p of e.ids){let m=e.byId[p];if(m===void 0||m.origin==="subagent"||m.blank&&(m.retainedBy.mainView??0)===0)continue;let T=Te(m,u),F=`${T} ${m.displayTitle} ${m.cwd??""}`.toLowerCase();if(!j.every(Q=>F.includes(Q)))continue;let U=a.get(p),A=d.has(p);J.push({session:m,status:U,column:fn(m,U,A),archived:A,project:T})}let _=new Map(O.map(({id:p})=>[p,[]]));for(let p of J)_.get(p.column)?.push(p);return O.map(p=>({...p,cards:(_.get(p.id)??[]).sort((m,T)=>T.session.updatedAt-m.session.updatedAt)}))}function gn(t){if(t===void 0||t.length!==O.length)return!1;let e=new Set(t);return e.size===O.length&&O.every(({id:a})=>e.has(a))}function hn(t){return gn(t)?[...t]:[...G]}function ze(t,e){let a=new Map(t.map(i=>[i.id,i]));return e.flatMap(i=>{let d=a.get(i);return d===void 0?[]:[d]})}function De(t,e,a){let i=t.indexOf(e),d=t.indexOf(a);if(i<0||d<0||i===d)return[...t];let u=[...t];u.splice(i,1);let j=u.indexOf(a);return u.splice(j,0,e),u}function Ie(){try{let t=ee()?.getItem(Se);if(t==null)return[...G];let e=JSON.parse(t);return Array.isArray(e)?hn(e.filter(a=>typeof a=="string")):[...G]}catch{return[...G]}}function Ee(t){try{ee()?.setItem(Se,JSON.stringify(t))}catch{}}function Z(t){return Math.max(R,Math.min(mn,t*.96))}function H(t,e){let a=Z(e);return Math.round(Math.min(a,Math.max(R,t)))}function Le(t){try{let e=ee()?.getItem(Ce),a=e==null?Number.NaN:Number(e);return H(Number.isFinite(a)?a:ye,t)}catch{return H(ye,t)}}function le(t){try{ee()?.setItem(Ce,String(Math.round(t)))}catch{}}function Ae(t,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&t.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Be(t){return t.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===t.cwd)?.worktree.branch}function We(t,e){let a=Math.max(0,Math.floor((e-t)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function Pe(t){let e=t.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),i=0;for(let d of t)i=(i*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:i}}function ee(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function bn(t){return t.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Oe=`:root {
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(t){let e=t("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function i({name:d,size:u=16}){return e.createElement("svg",{"aria-hidden":"true",width:u,height:u,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(d){let{Button:u,SearchInput:j,SidebarThreadCard:J}=d.coreUi,_;d.inject(["uiAnimations"],r=>{_=w=>r.uiAnimations.play("drawer-left",w)});let p;d.inject(["sidebarRight"],r=>{p=()=>r.sidebarRight.toggleExpanded()});let m,T,F=null,U={reference:void 0,sessionId:void 0},A=new Set,Q={getSnapshot:()=>U,subscribe(r){return A.add(r),()=>{A.delete(r)}}},ne="board",te,X=!1,re=!1,ae=new Set,ue={getSnapshot:()=>ne,subscribe(r){return ae.add(r),()=>{ae.delete(r)}}};function oe(r){if(ne!==r){ne=r;for(let w of ae)w()}}function ce(){U={reference:m,sessionId:T};for(let r of A)r()}function Y(){let r=F,w=m;F=null,m=void 0,T=void 0,ce(),window.requestAnimationFrame(()=>{r?.isConnected&&r.focus(),w?.release()})}function He(r){if(T===r)return!0;let w=document.activeElement;F=w instanceof HTMLElement?w:null;let S;try{S=d.sessions.retain(r,{source:"kanban"})}catch(M){return console.error("[amirreza-ui-kanban] could not open the thread",M),!1}S.ready.catch(M=>{console.error("[amirreza-ui-kanban] opening the thread failed",M)});let l=m;return m=S,T=r,ce(),l!==void 0&&window.requestAnimationFrame(()=>l.release()),d.uiWorkspace.openSession(r),!0}function pe(r){return e.createElement(e.Fragment,null,r.renderSlot("conversation.session",{view:"chat"}))}function je({renderFactorySlot:r,useSession:w,useConversation:S,useSessions:l,sessionId:M}){let x=w(h=>h),B=S(h=>h),z=l(h=>h.byId[M]?.blank),L=x?.blank??!0,I=x?.awaitingFirstTurn??!1,f=x?.running??!1,y=x?.promptAttempted??!1,D=x?.openState??"loading",W=(B?.activeTargets.size??0)>0||!L&&!I||f?"active":y?"engaging":"blank",V=W==="blank"&&D==="loading"&&z!==!0,P=W==="blank"&&(D==="open"||z===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},r("conversation.content",{variant:"embedded",phase:V?"settling":P?"hero":"active",hero:P},{slots:{views:pe}}))}function _e({title:r,subtitle:w,running:S,close:l,children:M}){let x=e.useRef(null),B=e.useRef(S),[z,L]=e.useState(()=>Le(window.innerWidth)),I=e.useRef(z),f=e.useRef(!1),[y,D]=e.useState(!1);B.current=S,I.current=z;function v(){return x.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let s=()=>{L(c=>H(c,v()))};return window.addEventListener("resize",s),()=>window.removeEventListener("resize",s)},[]),e.useLayoutEffect(()=>{let s=x.current;if(s===null)return;s.focus({preventScroll:!0}),_?.(s);let c=E=>{if(E.key!=="Escape"||E.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let N=s.querySelector("[data-conversation-content]");B.current&&N?.contains(document.activeElement)===!0||(E.preventDefault(),l())},C=E=>{let N=E.target;!(N instanceof Node)||s.contains(N)||N instanceof Element&&N.closest('dialog[open], [role="menu"], [role="listbox"], [popover]')!==null||l()};return document.addEventListener("keydown",c),document.addEventListener("pointerdown",C,!0),()=>{document.removeEventListener("keydown",c),document.removeEventListener("pointerdown",C,!0)}},[l]);function W(s){let C=x.current?.parentElement?.getBoundingClientRect().left??0;L(H(s-C,v()))}function V(s){s.button===0&&(s.preventDefault(),f.current=!0,D(!0),s.currentTarget.setPointerCapture(s.pointerId))}function P(s){f.current&&W(s.clientX)}function g(s){f.current&&(f.current=!1,D(!1),s.currentTarget.hasPointerCapture(s.pointerId)&&s.currentTarget.releasePointerCapture(s.pointerId),le(I.current))}function h(s){let c;if(s.key==="ArrowRight"?c=I.current+24:s.key==="ArrowLeft"?c=I.current-24:s.key==="Home"?c=R:s.key==="End"&&(c=Z(v())),c===void 0)return;s.preventDefault();let C=H(c,v());L(C),le(C)}return e.createElement("div",{ref:x,className:"ak-drawer","data-resizing":y||void 0,style:{width:z},role:"dialog","aria-modal":"false","aria-label":r,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},w),e.createElement("h2",{className:"ak-drawer-title"},r)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(u,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:l},e.createElement(i,{name:"close"})))),M,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":R,"aria-valuemax":Math.round(Z(v())),"aria-valuenow":Math.round(z),tabIndex:0,onPointerDown:V,onPointerMove:P,onPointerUp:g,onPointerCancel:g,onLostPointerCapture:g,onKeyDown:h}))}function Fe({renderSlot:r,renderFactorySlot:w,SessionProvider:S,sessionId:l,useSession:M,useConversation:x,useSessions:B,useWorkspaces:z,useSessionStatus:L,useContextMenu:I}){let f=B(n=>n),y=z(n=>n),D=L(n=>n),v=M(n=>n),W=x(n=>n),{getTriggerProps:V}=I(),P=e.useSyncExternalStore(ue.subscribe,ue.getSnapshot),g=e.useSyncExternalStore(Q.subscribe,Q.getSnapshot),[h,s]=e.useState(Ie),[c,C]=e.useState(""),[E,N]=e.useState(null),[Ue,Ve]=e.useState(()=>Date.now()),[Ke,me]=e.useState(null),K=e.useRef(null),[$e,$]=e.useState(null),ie=e.useMemo(()=>Me(y,f,D,c),[y,f,D,c]),qe=e.useMemo(()=>ze(ie,h),[ie,h]),se=ie.reduce((n,o)=>n+o.cards.length,0),Re=f.phase==="ready"&&(y.phase==="ready"||y.state==="error"),fe=l===void 0?void 0:f.byId[l]?.blank,Je=v?.blank??!0,Qe=v?.running??!1,ge=(W?.activeTargets.size??0)>0||!Je&&!(v?.awaitingFirstTurn??!1)||Qe?"active":v?.promptAttempted?"engaging":"blank",Xe=ge==="blank"&&(v?.openState??"cold")==="loading"&&fe!==!0,he=l===void 0||ge==="blank"&&((v?.openState??"cold")==="open"||fe===!0),Ye=Xe?"settling":he?"hero":"active",Ge=l===void 0?"New thread":f.byId[l]?.displayTitle??"Thread",Ze=l===void 0?"Conversation":de(y,f,l),en=g.sessionId===void 0?!1:D.get(g.sessionId)?.running??!1;e.useEffect(()=>{if(l===void 0){te=void 0;return}l!==te&&(re=X,te=l,X=!1);let n=f.byId[l];if(n===void 0)return;let o=X||re;X=n.blank===!1,re=!1,n.blank&&o&&(Y(),oe("chat"))},[l,f]),e.useEffect(()=>{let n=window.setInterval(()=>Ve(Date.now()),6e4);return()=>window.clearInterval(n)},[]);let nn=g.sessionId===void 0?"":f.byId[g.sessionId]?.displayTitle??"Thread",tn=g.sessionId===void 0?"Thread":de(y,f,g.sessionId);function be(n,o){let k=De(h,n,o);k.every((b,q)=>b===h[q])||(s(k),Ee(k))}function we(n,o){let k=h.indexOf(n),b=h[k+o];b!==void 0&&be(n,b)}function rn(n,o){K.current=o,me(o),$(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",o)}function ke(){K.current=null,me(null),$(null)}function an(n,o){if(K.current!==null){if(K.current===o){$(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",$(o)}}function on(n,o){n.preventDefault();let k=n.dataTransfer.getData("text/plain"),b=K.current??h.find(q=>q===k)??null;ke(),b!==null&&b!==o&&be(b,o)}function sn(){Y(),oe("chat")}function dn(){oe("board")}function ln(n){let o=n.session.displayTitle||"Untitled thread",k=Ae(n.session,n.status),b=Be(n.session),q=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ve=b??q,un=g.sessionId===n.session.id,xe=new Date(n.session.updatedAt),cn=Pe(n.project),pn={kind:"session",value:{sessionId:n.session.id,displayTitle:o}};return e.createElement(J,{...V(pn),key:n.session.id,className:"ak-card",isActive:un,"aria-disabled":n.archived||void 0,"aria-label":`${o} in ${n.project}${n.archived?" (archived)":""}`,title:o,workspace:n.project,badge:cn,activity:k===void 0?e.createElement("time",{dateTime:xe.toISOString(),title:xe.toLocaleString()},We(n.session.updatedAt,Ue)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":k.tone},k.label),detail:ve===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(i,{name:b===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:b??n.session.cwd},ve)),onClick:()=>{n.archived||(He(n.session.id)?N(null):N("Could not open this thread. Try again."))}})}return P==="chat"?e.createElement("div",{className:"ak-root","data-ak-mode":"chat","data-ak-session":l??"none"},e.createElement("div",{className:"ak-chat"},e.createElement("header",{className:"ak-chat-header"},e.createElement("div",{className:"ak-chat-heading"},e.createElement("span",{className:"ak-chat-eyebrow"},Ze),e.createElement("h1",{className:"ak-chat-title"},Ge)),e.createElement("div",{className:"ak-chat-actions"},e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the board",onClick:dn},e.createElement(i,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board")),l===void 0||p===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>p?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail")))),e.createElement("div",{className:"ak-chat-body"},w("conversation.content",{variant:"main",phase:Ye,hero:he},{slots:{views:pe}})))):e.createElement("div",{className:"ak-root","data-amirreza-kanban":"","data-ak-mode":"board","data-ak-session":l??"none"},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(i,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},se)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(j,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:c,onChange:n=>C(n.currentTarget.value)})),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:sn},e.createElement(i,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(i,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),l===void 0||p===void 0?null:e.createElement(u,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>p?.()},e.createElement(i,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),E===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,E),e.createElement(u,{size:"xs",onClick:()=>N(null)},"Dismiss")),y.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,y.error?.message??"Project names are unavailable; showing folder names instead.")):null,Re?se===0&&c.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):se===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",c.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(u,{size:"xs",className:"ak-toolbar-button",onClick:()=>C("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},qe.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":Ke===n.id||void 0,"data-drop-target":$e===n.id||void 0,"aria-label":n.title,onDragOver:o=>an(o,n.id),onDragLeave:o=>{let k=o.relatedTarget;k instanceof Node&&o.currentTarget.contains(k)||$(b=>b===n.id?null:b)},onDrop:o=>on(o,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:o=>rn(o,n.id),onDragEnd:ke,onKeyDown:o=>{o.key==="ArrowLeft"?(o.preventDefault(),we(n.id,-1)):o.key==="ArrowRight"&&(o.preventDefault(),we(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(i,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(ln))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),g.reference!==void 0&&g.sessionId!==void 0?e.createElement(_e,{title:nn||"Thread",subtitle:tn,running:en,close:Y},e.createElement(S,{session:g.reference},r("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let r=document.createElement("style");return r.dataset.dshKanban="",r.textContent=Oe,document.head.append(r),()=>r.remove()},"kanban: styles"),d.effect(()=>{let r=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(r),Y()}},"kanban: main takeover"),d.slots.inject("main.conversation",()=>d.slots.register({name:"main.conversation",priority:-1,children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},Fe)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},je))}}}});})();
