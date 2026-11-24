"use strict";(()=>{function J(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running??r.running)return{label:"Running",tone:"running"};if(e?.completionUnread)return{label:"Finished",tone:"finished"}}function X(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function Z(r,e){let h=Math.floor((e-r)/6e4);return h<1?"Now":h<60?`${h}m`:h<1440?`${Math.floor(h/60)}h`:`${Math.floor(h/1440)}d`}function R(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],h=e.length>1?e.slice(0,2).map(a=>Array.from(a)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),u=0;for(let a of r)u=(u*31+(a.codePointAt(0)??0))%4;return{initials:h.toUpperCase(),tone:u}}function ee(r,e){return e.updatedAt-r.updatedAt}function te(r){return r.flatMap(e=>e.sessions).sort(ee)}function se(r,e,h){let u=new Map,a=new Map,n=new Set(r.archivedSessionIds),f=h.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let d of r.items){let c={id:`workspace:${d.workspaceId}`,workspaceId:d.workspaceId,title:d.title,sessions:[]};for(let v of d.sessionIds)a.set(v,c);u.set(c.id,c)}for(let d of e.ids){let c=e.byId[d];if(!c||n.has(d)||c.origin==="subagent"||c.blank&&!c.retainedBy.mainView)continue;let v=c.cwd,g=`folder:${v??""}`,b=a.get(d)??u.get(g)??{id:g,title:v?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:v,sessions:[]},w=`${b.title} ${v??""} ${c.displayTitle}`.toLowerCase();f.every(S=>w.includes(S))&&(b.sessions.push(c),u.set(b.id,b))}return[...u.values()].flatMap(d=>!d.sessions.length&&(d.workspaceId===void 0||f.length)?[]:(d.sessions.sort(ee),[d]))}var re=`/* Keep DSH's Settings owner mounted. Only the path to our workspace slot is visible. */
[data-slot="sidebar"] > div:has(.dsh-threads-frame) {
  padding: 0;

  > :not(:has(.dsh-threads-frame)) {
    display: none;
  }

  > div:has(.dsh-threads-frame) {
    margin: 0;

    > :not(:has(.dsh-threads-frame)) {
      display: none;
    }

    > div:has(.dsh-threads-frame) {
      display: block;
      margin: 0;
      overflow: hidden;

      &::before,
      &::after,
      > :not(:has(.dsh-threads-frame)) {
        display: none;
      }

      > div:has(.dsh-threads-frame) {
        height: 100%;
        min-height: 0;
      }
    }
  }
}
.dsh-threads-frame {
  height: 100%;
  min-height: 0;
}
.dsh-threads {
  --threads-muted: var(--dsw-alias-label-secondary, #71717a);
  --threads-border: var(--dsw-alias-border-l4, #e4e4e7);
  --threads-group-row-height: 38px;
  display: flex;
  flex: 1 1 auto;
  flex-direction: column;
  min-width: 0;
  min-height: 0;
  height: 100%;
  color: var(--dsw-alias-label-primary, CanvasText);
  font-size: 13px;
  line-height: 1.4;
}
.dsh-threads-titlebar {
  display: none;
}
html[data-platform="darwin"]:not([data-fullscreen]) .dsh-threads-titlebar {
  display: block;
  flex: 0 0 var(--dsh-frame-top-clearance, 48px);
}
.dsh-threads-header {
  display: flex;
  align-items: center;
  gap: 6px;
  padding: 12px 10px;
  border-bottom: 1px solid var(--threads-border);
}
.dsh-threads-body {
  flex: 1 1 auto;
  min-height: 0;
  overflow: auto;
  overscroll-behavior: contain;
  scrollbar-width: thin;
  padding: 12px 8px;
}
.dsh-threads-section {
  display: flex;
  align-items: center;
  justify-content: space-between;
  min-height: 24px;
  margin: 0 5px 7px;
  padding: 0 3px;
  color: var(--threads-muted);
  font-size: 11px;
  font-weight: 600;
  letter-spacing: 0.04em;
}
.dsh-threads-section h2 {
  margin: 0;
  font: inherit;
}
.dsh-threads-section span,
.dsh-threads-count {
  font-variant-numeric: tabular-nums;
}
.dsh-threads-group > summary {
  box-sizing: border-box;
  display: flex;
  align-items: center;
  gap: 7px;
  min-height: var(--threads-group-row-height);
  border-radius: 7px;
  padding: 3px 7px;
  color: var(--threads-muted);
  font-weight: 500;
  cursor: pointer;
  list-style: none;
}
.dsh-core-ui-group-with-action:has(.dsh-core-ui-group-action > button)
  > .dsh-threads-group
  > summary {
  padding-inline-end: 36px;
}
.dsh-core-ui-group-with-action:has(> .dsh-threads-group) > .dsh-core-ui-group-action {
  inset-block-start: 0;
  display: flex;
  align-items: center;
  block-size: var(--threads-group-row-height);
  pointer-events: none;
}
@media (hover: hover) {
  .dsh-core-ui-group-with-action:has(> .dsh-threads-group) > .dsh-core-ui-group-action > button {
    opacity: 0;
    pointer-events: none;
  }
  .dsh-core-ui-group-with-action:has(> .dsh-threads-group > summary:is(:hover, :focus-visible))
    > .dsh-core-ui-group-action
    > button,
  .dsh-core-ui-group-with-action:has(> .dsh-threads-group)
    > .dsh-core-ui-group-action
    > button:is(:hover, :focus-visible) {
    opacity: 1;
    pointer-events: auto;
  }
}
.dsh-threads-group > summary::-webkit-details-marker {
  display: none;
}
.dsh-threads-group > summary:hover {
  background: var(--dsw-alias-interactive-bg-hover);
  color: inherit;
}
.dsh-threads-group > summary:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary);
  outline-offset: -2px;
}
.dsh-threads-group .dsh-threads-chevron {
  rotate: -90deg;
}
.dsh-threads-group[open] .dsh-threads-chevron {
  rotate: 0deg;
}
.dsh-threads-name {
  min-width: 0;
  flex: 1;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}
.dsh-threads svg {
  flex-shrink: 0;
}
.dsh-threads-count {
  color: var(--threads-muted);
  font-size: 11px;
  font-weight: 400;
}
.dsh-threads-list {
  display: grid;
  gap: 2px;
  margin: 2px 0 8px 6px;
  padding: 0;
  list-style: none;
}
.dsh-threads-list-flat {
  margin-inline-start: 0;
}
.dsh-threads-list > li {
  position: relative;
  min-width: 0;
}
.dsh-threads-list > li:has(> .dsh-threads-archive) > .dsh-core-ui-thread-card {
  padding-inline-end: 34px;
}
.dsh-threads-archive {
  position: absolute;
  inset-block-start: 50%;
  inset-inline-end: 4px;
  translate: 0 -50%;
}
@media (hover: hover) {
  .dsh-threads-list > li:not(:hover, :focus-within) > .dsh-threads-archive {
    opacity: 0;
    pointer-events: none;
  }
}
.dsh-threads-empty {
  margin: 4px;
  border: 1px dashed var(--threads-border);
  border-radius: 9px;
  padding: 13px 10px;
  color: var(--threads-muted);
  font-size: 12px;
}
.dsh-threads-empty strong {
  display: block;
  margin-bottom: 2px;
  color: var(--dsw-alias-label-primary, CanvasText);
  font-weight: 500;
}
.dsh-threads-footer {
  display: flex;
  align-items: center;
  justify-content: space-between;
  margin-block-start: auto;
  gap: 7px;
  min-height: 38px;
  border-top: 1px solid var(--threads-border);
  padding: 5px 13px;
  color: var(--threads-muted);
  font-size: 11px;
}
.dsh-threads[data-compact="true"] .dsh-threads-footer {
  justify-content: center;
  padding-inline: 0;
}
.dsh-threads[data-compact="true"] .dsh-threads-header {
  justify-content: center;
  padding-inline: 0;
  border-bottom: 0;
}
`;var F={kind:"amirreza-ui-sidebar-left.view",value:{}},xe="amirreza-ui-sidebar-left",ne=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(r){let e=r("react"),{createPortal:h}=r("react-dom"),u={panel:"M3 4h14v12H3z M8 4v12",settings:"M8 3h4l.7 2.1 2 .9 2.1-.7 2 3.4-1.5 1.7v2.2l1.5 1.7-2 3.4-2.1-.7-2 .9L12 20H8l-.7-2.1-2-.9-2.1.7-2-3.4 1.5-1.7v-2.2L1.2 8.7l2-3.4 2.1.7 2-.9z M13 11.5a3 3 0 1 1-6 0 3 3 0 0 1 6 0z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chevron:"m6 8 4 4 4-4",plus:"M10 4v12M4 10h12",archive:"M3 3h14v4H3z M4.5 7v10h11V7 M8 10.5h4"};function a({name:n}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${n}`},e.createElement("path",{d:u[n]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(n){let{Button:f,SearchInput:d,SidebarThreadCard:c,SidebarGroup:v}=n.coreUi,g="workspace",b=!1,w,S=new Set,oe=()=>g,ie=s=>ne.some(({id:o})=>o===s);function ae(s){return S.add(s),()=>{S.delete(s)}}n.inject(["configForms"],s=>{w=s.configForms.get(xe);let o=()=>{if(b)return;let i=w?.getSnapshot();if(!(i?.status!=="ready"||i.value===void 0)&&!(!ie(i.value.view)||i.value.view===g)){g=i.value.view;for(let m of S)m()}};n.effect(()=>{o();let i=w?.subscribe(o);return()=>i?.()},"Threads: saved view")}),n.effect(()=>n.contextMenus.register({id:F.kind,target:F.kind,order:0,resolve:()=>ne.map(({id:s,label:o})=>({id:s,label:g===s?`${o} (current)`:o,disabled:g===s,run(){g=s,b=!0;for(let i of S)i();w?.set("view",s).catch(()=>{})}}))}),"Threads: view options");let H=null,L=new Set,de=()=>H;function le(s){return L.add(s),()=>{L.delete(s)}}function ce(s){H=s;for(let o of L)o()}function pe({t:s,openSettings:o,settingsOpen:i,settingsShortcut:m}){let p=e.useSyncExternalStore(le,de),y=s("trigger");return p?h(e.createElement(f,{"aria-label":y,title:y,"aria-haspopup":"dialog","aria-expanded":i,"aria-keyshortcuts":m?.aria,onClick:()=>o()},e.createElement(a,{name:"settings"})),p):null}function he({workspaceId:s,title:o,useWorkspaceAccess:i}){let m=i(s,"session/create"),p=`New thread in ${o}`;return m?e.createElement(f,{size:"xs","aria-label":p,title:p,onClick:()=>n.uiWorkspace.startSession(s)},e.createElement(a,{name:"plus"})):null}function ue({target:s,useSessionAccess:o}){if(!o(s.value.sessionId,"workspace/archiveSession"))return null;async function m(){let p=n.contextMenus.resolve(s);try{let y=()=>p.source.getSnapshot().find(k=>k.commandId==="session.archive"),M=y();if(M)p.select(M.id);else{await p.ready;let k=y();k&&p.select(k.id)}}finally{p.dispose()}}return e.createElement(f,{className:"dsh-threads-archive",size:"xs","aria-label":`Archive thread: ${s.value.displayTitle}`,title:"Archive thread",onClick:()=>{m()}},e.createElement(a,{name:"archive"}))}function ge({wide:s,useContextMenu:o,useRemoteAccess:i,useSessionAccess:m,useWorkspaceAccess:p,useSessions:y,useSessionStatus:M,useWorkspaces:k,usePanelInfo:me}){let fe=i("session/create"),A=y(t=>t),ve=M(t=>t),z=k(t=>t),be=me(t=>t.activePanelId),[C,ye]=e.useState(""),x=e.useSyncExternalStore(ae,oe)==="recent",{getTriggerProps:V}=o(),P=V(F),j=A.phase==="ready"&&z.phase==="ready",T=e.useMemo(()=>se(z,A,C),[z,A,C]),I=C.trim().length>0,E=new Map(T.flatMap(t=>t.sessions.map(l=>[l.id,t.title]))),B=E.size,we=Date.now(),N=!s,_=N?"Expand Threads":"Collapse Threads";function G(t){return e.createElement("ul",{className:x?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(l=>{let U=be===null&&!!l.retainedBy.mainView,O=l.displayTitle||"New thread",K={kind:"session",value:{sessionId:l.id,displayTitle:O}},W=E.get(l.id)??"Other threads",Se=R(W),q=new Date(l.updatedAt),Q=l.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),$=J(l,ve.get(l.id)),D=X(l),Y=D??(Q===W?void 0:Q);return e.createElement("li",{key:l.id},e.createElement(c,{...V(K),isActive:U,"aria-current":U?"page":void 0,title:O,workspace:W,badge:Se,activity:$?e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":$.tone},$.label):e.createElement("time",{dateTime:q.toISOString(),title:q.toLocaleString()},Z(l.updatedAt,we)),detail:Y&&e.createElement(e.Fragment,null,e.createElement(a,{name:D?"branch":"folder"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:D??l.cwd},Y)),onClick:()=>n.uiWorkspace.openSession(l.id)}),e.createElement(ue,{target:K,useSessionAccess:m}))}))}return e.createElement("div",{className:"dsh-threads-frame"},e.createElement("nav",{...P,className:"dsh-threads","aria-label":"Threads","data-compact":N,onContextMenu:t=>{t.target instanceof HTMLInputElement||P.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||P.onKeyDown?.(t)}},e.createElement("style",null,re),e.createElement("div",{className:"dsh-threads-titlebar","data-window-drag":"","aria-hidden":"true"}),e.createElement("header",{className:"dsh-threads-header"},!N&&e.createElement(d,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:C,onChange:t=>ye(t.currentTarget.value)}),e.createElement(f,{"data-modal-autofocus":"","data-sidebar-toggle":"","aria-label":_,title:_,"aria-expanded":s,onClick:()=>n.layout.toggleSidebar()},e.createElement(a,{name:"panel"}))),!N&&e.createElement("div",{className:"dsh-threads-body"},e.createElement("div",{className:"dsh-threads-section"},e.createElement("h2",null,I?"Search results":x?"Recently updated":"Projects"),x?fe&&e.createElement(f,{size:"xs","aria-label":"New thread",title:"New thread",onClick:()=>n.uiWorkspace.startSession()},e.createElement(a,{name:"plus"})):e.createElement("span",null,j?T.length:"\u2013")),j?(x?B===0:T.length===0)?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,I?"No matching threads":"No threads yet"),I?"Try a thread title or project name.":"Your threads will appear here."):x?G(te(T)):T.map(t=>e.createElement(v,{key:`${t.id}:${I}`,open:!0,className:"dsh-threads-group",action:t.workspaceId!==void 0&&e.createElement(he,{workspaceId:t.workspaceId,title:t.title,useWorkspaceAccess:p}),label:e.createElement(e.Fragment,null,e.createElement(a,{name:"chevron"}),e.createElement(a,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},t.sessions.length>0&&G(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},s&&e.createElement("span",null,j&&`${B} ${B===1?"thread":"threads"}`),e.createElement("span",{ref:ce}))))}n.slots.inject("sidebar.workspaces",()=>n.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},ge)),n.slots.inject("settings.launcher",()=>n.slots.register({name:"settings.launcher",id:"amirreza-ui-sidebar-left",priority:-1,locale:"settings"},pe))}}}});})();
