"use strict";(()=>{var H=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle threads"},{id:"archived",title:"Archived",empty:"No archived threads"}],G=H.map(({id:t})=>t),Q=360,mn=1100,Ce=760,Ne="amirreza-kanban.columns",Te="amirreza-kanban.drawerWidth";function fn(t,e,a){return a?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&t.running===!0?"running":"idle"}function Ie(t){let e=new Map;for(let a of t.items)for(let s of a.sessionIds)e.has(s)||e.set(s,a);return e}function Me(t,e){let a=e.get(t.id);return a!==void 0?a.title:t.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads"}function ce(t,e,a){let s=e.byId[a];return s===void 0?"Thread":Me(s,Ie(t))}function ze(t,e,a,s){let d=new Set(t.archivedSessionIds),p=Ie(t),_=bn(s),R=[];for(let f of e.ids){let g=e.byId[f];if(g===void 0||g.origin==="subagent"||g.blank&&(g.retainedBy.mainView??0)===0)continue;let T=Me(g,p),F=`${T} ${g.displayTitle} ${g.cwd??""}`.toLowerCase();if(!_.every(X=>F.includes(X)))continue;let U=a.get(f),W=d.has(f);R.push({session:g,status:U,column:fn(g,U,W),archived:W,project:T})}let K=new Map(H.map(({id:f})=>[f,[]]));for(let f of R)K.get(f.column)?.push(f);return H.map(f=>({...f,cards:(K.get(f.id)??[]).sort((g,T)=>T.session.updatedAt-g.session.updatedAt)}))}function gn(t){if(t===void 0||t.length!==H.length)return!1;let e=new Set(t);return e.size===H.length&&H.every(({id:a})=>e.has(a))}function hn(t){return gn(t)?[...t]:[...G]}function De(t,e){let a=new Map(t.map(s=>[s.id,s]));return e.flatMap(s=>{let d=a.get(s);return d===void 0?[]:[d]})}function Ee(t,e,a){let s=t.indexOf(e),d=t.indexOf(a);if(s<0||d<0||s===d)return[...t];let p=[...t];p.splice(s,1);let _=p.indexOf(a);return p.splice(_,0,e),p}function Le(){try{let t=ee()?.getItem(Ne);if(t==null)return[...G];let e=JSON.parse(t);return Array.isArray(e)?hn(e.filter(a=>typeof a=="string")):[...G]}catch{return[...G]}}function Ae(t){try{ee()?.setItem(Ne,JSON.stringify(t))}catch{}}function Z(t){return Math.max(Q,Math.min(mn,t*.96))}function j(t,e){let a=Z(e);return Math.round(Math.min(a,Math.max(Q,t)))}function Be(t){try{let e=ee()?.getItem(Te),a=e==null?Number.NaN:Number(e);return j(Number.isFinite(a)?a:Ce,t)}catch{return j(Ce,t)}}function pe(t){try{ee()?.setItem(Te,String(Math.round(t)))}catch{}}function We(t,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&t.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Oe(t){return t.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===t.cwd)?.worktree.branch}function Pe(t,e){let a=Math.max(0,Math.floor((e-t)/6e4));return a<1?"Now":a<60?`${a}m`:a<1440?`${Math.floor(a/60)}h`:`${Math.floor(a/1440)}d`}function He(t){let e=t.match(/[\p{L}\p{N}]+/gu)??[],a=e.length>1?e.slice(0,2).map(d=>Array.from(d)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),s=0;for(let d of t)s=(s*31+(d.codePointAt(0)??0))%4;return{initials:a.toUpperCase(),tone:s}}function ee(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function bn(t){return t.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var je=`:root {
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-kanban",factory(t){let e=t("react"),a={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",check:"m4 10 4 4 8-9",close:"M5 5l10 10M15 5L5 15",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",panel:"M3 4h14v12H3z M8 4v12",plus:"M10 4v12M4 10h12",rail:"M13 4h4v12h-4 M3 4h10v12H3z"};function s({name:d,size:p=16}){return e.createElement("svg",{"aria-hidden":"true",width:p,height:p,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:a[d]}))}return{inject:["slots","layout","sessions","uiWorkspace","coreUi"],apply(d){let{Button:p,SearchInput:_,SidebarThreadCard:R}=d.coreUi,K;d.inject(["uiAnimations"],r=>{K=l=>r.uiAnimations.play("drawer-left",l)});let f;d.inject(["sidebarRight"],r=>{f=()=>r.sidebarRight.toggleExpanded()});let g,T,F=null,U={reference:void 0,sessionId:void 0},W=new Set,X={getSnapshot:()=>U,subscribe(r){return W.add(r),()=>{W.delete(r)}}},ne="board",te=new Set,me={getSnapshot:()=>ne,subscribe(r){return te.add(r),()=>{te.delete(r)}}};function re(r){if(ne!==r){ne=r;for(let l of te)l()}}let ae,oe=new Set,fe={getSnapshot:()=>ae,subscribe(r){return oe.add(r),()=>{oe.delete(r)}}};function ie(r){if(ae!==r){ae=r;for(let l of oe)l()}}function ge(){U={reference:g,sessionId:T};for(let r of W)r()}function Y(){let r=F,l=g;F=null,g=void 0,T=void 0,ge(),window.requestAnimationFrame(()=>{r?.isConnected&&r.focus(),l?.release()})}function _e(r){if(T===r)return!0;let l=document.activeElement;F=l instanceof HTMLElement?l:null;let c;try{c=d.sessions.retain(r,{source:"kanban"})}catch(v){return console.error("[amirreza-ui-kanban] could not open the thread",v),!1}c.ready.catch(v=>{console.error("[amirreza-ui-kanban] opening the thread failed",v)});let u=g;return g=c,T=r,ge(),u!==void 0&&window.requestAnimationFrame(()=>u.release()),d.uiWorkspace.openSession(r),ie(r),!0}function Ke(){let r=d.sessions.list.getSnapshot(),l;for(let c of r.ids){let u=r.byId[c];u===void 0||!u.blank||u.origin==="subagent"||(l===void 0||u.updatedAt>l.updatedAt)&&(l={id:c,updatedAt:u.updatedAt})}l!==void 0&&(ie(l.id),Y(),re("chat"),d.uiWorkspace.openSession(l.id))}function se(){window.setTimeout(Ke,350)}function Fe(){d.uiWorkspace.startSession(),se()}function he(r){return e.createElement(e.Fragment,null,r.renderSlot("conversation.session",{view:"chat"}))}function Ue({renderFactorySlot:r,useSession:l,useConversation:c,useSessions:u,sessionId:v}){let h=l(D=>D),O=c(D=>D),I=u(D=>D.byId[v]?.blank),y=h?.blank??!0,b=h?.awaitingFirstTurn??!1,C=h?.running??!1,V=h?.promptAttempted??!1,M=h?.openState??"loading",A=(O?.activeTargets.size??0)>0||!y&&!b||C?"active":V?"engaging":"blank",P=A==="blank"&&M==="loading"&&I!==!0,z=A==="blank"&&(M==="open"||I===!0);return e.createElement("div",{className:"ak-drawer-body","data-amirreza-kanban-conversation":""},r("conversation.content",{variant:"embedded",phase:P?"settling":z?"hero":"active",hero:z},{slots:{views:he}}))}function Ve({title:r,subtitle:l,running:c,close:u,children:v}){let h=e.useRef(null),O=e.useRef(c),[I,y]=e.useState(()=>Be(window.innerWidth)),b=e.useRef(I),C=e.useRef(!1),[V,M]=e.useState(!1);O.current=c,b.current=I;function m(){return h.current?.parentElement?.clientWidth??window.innerWidth}e.useEffect(()=>{let o=()=>{y(w=>j(w,m()))};return window.addEventListener("resize",o),()=>window.removeEventListener("resize",o)},[]),e.useLayoutEffect(()=>{let o=h.current;if(o===null)return;o.focus({preventScroll:!0}),K?.(o);let w=E=>{if(E.key!=="Escape"||E.defaultPrevented||document.querySelector('dialog[open], [role="menu"], [role="listbox"]')!==null)return;let B=o.querySelector("[data-conversation-content]");O.current&&B?.contains(document.activeElement)===!0||(E.preventDefault(),u())},N=E=>{let B=E.target;!(B instanceof Node)||o.contains(B)||B instanceof Element&&B.closest('dialog[open], [role="menu"], [role="listbox"], [popover]')!==null||u()};return document.addEventListener("keydown",w),document.addEventListener("pointerdown",N,!0),()=>{document.removeEventListener("keydown",w),document.removeEventListener("pointerdown",N,!0)}},[u]);function A(o){let N=h.current?.parentElement?.getBoundingClientRect().left??0;y(j(o-N,m()))}function P(o){o.button===0&&(o.preventDefault(),C.current=!0,M(!0),o.currentTarget.setPointerCapture(o.pointerId))}function z(o){C.current&&A(o.clientX)}function S(o){C.current&&(C.current=!1,M(!1),o.currentTarget.hasPointerCapture(o.pointerId)&&o.currentTarget.releasePointerCapture(o.pointerId),pe(b.current))}function D(o){let w;if(o.key==="ArrowRight"?w=b.current+24:o.key==="ArrowLeft"?w=b.current-24:o.key==="Home"?w=Q:o.key==="End"&&(w=Z(m())),w===void 0)return;o.preventDefault();let N=j(w,m());y(N),pe(N)}return e.createElement("div",{ref:h,className:"ak-drawer","data-resizing":V||void 0,style:{width:I},role:"dialog","aria-modal":"false","aria-label":r,tabIndex:-1},e.createElement("header",{className:"ak-drawer-header"},e.createElement("div",{className:"ak-drawer-heading"},e.createElement("span",{className:"ak-drawer-eyebrow"},l),e.createElement("h2",{className:"ak-drawer-title"},r)),e.createElement("div",{className:"ak-drawer-actions"},e.createElement(p,{className:"ak-drawer-close",size:"icon-sm","aria-label":"Close thread",title:"Close",onClick:u},e.createElement(s,{name:"close"})))),v,e.createElement("div",{className:"ak-drawer-resize",role:"separator","aria-orientation":"vertical","aria-label":"Resize thread drawer","aria-valuemin":Q,"aria-valuemax":Math.round(Z(m())),"aria-valuenow":Math.round(I),tabIndex:0,onPointerDown:P,onPointerMove:z,onPointerUp:S,onPointerCancel:S,onLostPointerCapture:S,onKeyDown:D}))}function $e({renderSlot:r,renderFactorySlot:l,SessionProvider:c,sessionId:u,useSessions:v,useWorkspaces:h,useSessionStatus:O,useContextMenu:I}){let y=v(n=>n),b=h(n=>n),C=O(n=>n),{getTriggerProps:V}=I(),M=e.useSyncExternalStore(me.subscribe,me.getSnapshot),m=e.useSyncExternalStore(X.subscribe,X.getSnapshot),A=e.useSyncExternalStore(fe.subscribe,fe.getSnapshot),[P,z]=e.useState(void 0),[S,D]=e.useState(Le),[o,w]=e.useState(""),[N,E]=e.useState(null),[B,qe]=e.useState(()=>Date.now()),[Je,be]=e.useState(null),$=e.useRef(null),[Qe,q]=e.useState(null),de=e.useMemo(()=>ze(b,y,C,o),[b,y,C,o]),Re=e.useMemo(()=>De(de,S),[de,S]),le=de.reduce((n,i)=>n+i.cards.length,0),Xe=y.phase==="ready"&&(b.phase==="ready"||b.state==="error"),L=A??u,ue=L===void 0?void 0:y.byId[L],we=ue===void 0||ue.blank===!0,Ye=we?"hero":"active",Ge=ue?.displayTitle??"New thread",Ze=L===void 0?"Conversation":ce(b,y,L),en=m.sessionId===void 0?!1:C.get(m.sessionId)?.running??!1;e.useEffect(()=>{if(M!=="chat"||L===void 0){z(void 0);return}let n;try{n=d.sessions.retain(L,{source:"kanban-chat"})}catch{z(void 0);return}return z(n),()=>{n.release(),z(void 0)}},[M,L]),e.useEffect(()=>{let n=window.setInterval(()=>qe(Date.now()),6e4);return()=>window.clearInterval(n)},[]);let nn=m.sessionId===void 0?"":y.byId[m.sessionId]?.displayTitle??"Thread",tn=m.sessionId===void 0?"Thread":ce(b,y,m.sessionId);function ke(n,i){let x=Ee(S,n,i);x.every((k,J)=>k===S[J])||(D(x),Ae(x))}function ve(n,i){let x=S.indexOf(n),k=S[x+i];k!==void 0&&ke(n,k)}function rn(n,i){$.current=i,be(i),q(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",i)}function xe(){$.current=null,be(null),q(null)}function an(n,i){if($.current!==null){if($.current===i){q(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",q(i)}}function on(n,i){n.preventDefault();let x=n.dataTransfer.getData("text/plain"),k=$.current??S.find(J=>J===x)??null;xe(),k!==null&&k!==i&&ke(k,i)}function sn(){let n=m.sessionId??u;n!==void 0&&ie(n),Y(),re("chat")}function dn(){re("board")}function ln(n){let i=n.session.displayTitle||"Untitled thread",x=We(n.session,n.status),k=Oe(n.session),J=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),ye=k??J,un=m.sessionId===n.session.id,Se=new Date(n.session.updatedAt),cn=He(n.project),pn={kind:"session",value:{sessionId:n.session.id,displayTitle:i}};return e.createElement(R,{...V(pn),key:n.session.id,className:"ak-card",isActive:un,"aria-disabled":n.archived||void 0,"aria-label":`${i} in ${n.project}${n.archived?" (archived)":""}`,title:i,workspace:n.project,badge:cn,activity:x===void 0?e.createElement("time",{dateTime:Se.toISOString(),title:Se.toLocaleString()},Pe(n.session.updatedAt,B)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":x.tone},x.label),detail:ye===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(s,{name:k===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:k??n.session.cwd},ye)),onClick:()=>{n.archived||(_e(n.session.id)?E(null):E("Could not open this thread. Try again."))}})}return M==="chat"?e.createElement("div",{className:"ak-root","data-ak-mode":"chat","data-ak-session":L??"none"},e.createElement("div",{className:"ak-chat"},e.createElement("header",{className:"ak-chat-header"},e.createElement("div",{className:"ak-chat-heading"},e.createElement("span",{className:"ak-chat-eyebrow"},Ze),e.createElement("h1",{className:"ak-chat-title"},Ge)),e.createElement("div",{className:"ak-chat-actions"},e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the board",onClick:dn},e.createElement(s,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board")),L===void 0||f===void 0?null:e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>f?.()},e.createElement(s,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail")))),e.createElement("div",{className:"ak-chat-body"},P===void 0?e.createElement("div",{className:"ak-state",role:"status"},"Loading conversation\u2026"):e.createElement(c,{session:P},l("conversation.content",{variant:"main",phase:Ye,hero:we},{slots:{views:he}}))))):e.createElement("div",{className:"ak-root","data-amirreza-kanban":"","data-ak-mode":"board","data-ak-session":A??u??"none"},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(s,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"All threads"),e.createElement("span",{className:"ak-title-count"},le)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(_,{"aria-label":"Search all threads",placeholder:"Search all threads\u2026",value:o,onChange:n=>w(n.currentTarget.value)})),e.createElement(p,{size:"xs",className:"ak-toolbar-button","data-ak-new-thread":"",title:"Start a new thread",onClick:Fe},e.createElement(s,{name:"plus"}),e.createElement("span",{className:"ak-toolbar-button-label"},"New thread")),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show the standard chat view",onClick:sn},e.createElement(s,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat view")),e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide navigation",onClick:()=>d.layout.toggleSidebar()},e.createElement(s,{name:"panel"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Navigation")),(A??u)===void 0||f===void 0?null:e.createElement(p,{size:"xs",className:"ak-toolbar-button",title:"Show or hide the right rail",onClick:()=>f?.()},e.createElement(s,{name:"rail"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Right rail"))),N===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,N),e.createElement(p,{size:"xs",onClick:()=>E(null)},"Dismiss")),b.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,b.error?.message??"Project names are unavailable; showing folder names instead.")):null,Xe?le===0&&o.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads yet"),e.createElement("span",null,"Threads from every workspace appear here.")):le===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No threads match \u201C",o.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(p,{size:"xs",className:"ak-toolbar-button",onClick:()=>w("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"All threads board"},Re.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":Je===n.id||void 0,"data-drop-target":Qe===n.id||void 0,"aria-label":n.title,onDragOver:i=>an(i,n.id),onDragLeave:i=>{let x=i.relatedTarget;x instanceof Node&&i.currentTarget.contains(x)||q(k=>k===n.id?null:k)},onDrop:i=>on(i,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:i=>rn(i,n.id),onDragEnd:xe,onKeyDown:i=>{i.key==="ArrowLeft"?(i.preventDefault(),ve(n.id,-1)):i.key==="ArrowRight"&&(i.preventDefault(),ve(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(s,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(ln))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")),m.reference!==void 0&&m.sessionId!==void 0?e.createElement(Ve,{title:nn||"Thread",subtitle:tn,running:en,close:Y},e.createElement(c,{session:m.reference},r("amirreza-kanban.drawer",{}))):null)}d.effect(()=>{let r=c=>{let u=c.target;if(!(u instanceof Element))return;let v=u.closest("button, [role='button']");if(!(v instanceof HTMLElement)||v.hasAttribute("data-ak-new-thread"))return;let h=`${v.getAttribute("aria-label")??""} ${v.textContent??""}`.toLowerCase();!h.includes("new session")&&!h.includes("new thread")||se()},l=c=>{c.repeat||!c.altKey||!(c.metaKey||c.ctrlKey)||c.code==="KeyN"&&se()};return document.addEventListener("click",r,!0),document.addEventListener("keydown",l,!0),()=>{document.removeEventListener("click",r,!0),document.removeEventListener("keydown",l,!0)}},"kanban: new session actions"),d.effect(()=>{let r=document.createElement("style");return r.dataset.dshKanban="",r.textContent=je,document.head.append(r),()=>r.remove()},"kanban: styles"),d.effect(()=>{let r=window.setTimeout(()=>{window.innerWidth<1024||document.querySelector("[data-sidebar-collapsed]")===null&&d.layout.toggleSidebar()},0);return()=>{window.clearTimeout(r),Y()}},"kanban: main takeover"),d.slots.inject("main.conversation",()=>d.slots.register({name:"main.conversation",priority:-1,children:{"amirreza-kanban.drawer":{kind:"single",scope:"session"}}},$e)),d.slots.inject("amirreza-kanban.drawer",()=>d.slots.register({name:"amirreza-kanban.drawer"},Ue))}}}});})();
