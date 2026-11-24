"use strict";(()=>{function J(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running??r.running)return{label:"Running",tone:"running"};if(e?.completionUnread)return{label:"Finished",tone:"finished"}}function X(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function Z(r,e){let c=Math.floor((e-r)/6e4);return c<1?"Now":c<60?`${c}m`:c<1440?`${Math.floor(c/60)}h`:`${Math.floor(c/1440)}d`}function R(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],c=e.length>1?e.slice(0,2).map(o=>Array.from(o)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),h=0;for(let o of r)h=(h*31+(o.codePointAt(0)??0))%4;return{initials:c.toUpperCase(),tone:h}}function ee(r,e){return e.updatedAt-r.updatedAt}function te(r){return r.flatMap(e=>e.sessions).sort(ee)}function se(r,e,c){let h=new Map,o=new Map,n=new Set(r.archivedSessionIds),u=c.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let a of r.items){let d={id:`workspace:${a.workspaceId}`,workspaceId:a.workspaceId,title:a.title,sessions:[]};for(let g of a.sessionIds)o.set(g,d);h.set(d.id,d)}for(let a of e.ids){let d=e.byId[a];if(!d||n.has(a)||d.origin==="subagent"||d.blank&&!d.retainedBy.mainView)continue;let g=d.cwd,v=`folder:${g??""}`,m=o.get(a)??h.get(v)??{id:v,title:g?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:g,sessions:[]},I=`${m.title} ${g??""} ${d.displayTitle}`.toLowerCase();u.every(N=>I.includes(N))&&(m.sessions.push(d),h.set(m.id,m))}return[...h.values()].flatMap(a=>!a.sessions.length&&(a.workspaceId===void 0||u.length)?[]:(a.sessions.sort(ee),[a]))}var re=`/* Keep DSH's Settings owner mounted. Only the path to our workspace slot is visible. */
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
`;var D={kind:"amirreza-ui-sidebar-left.view",value:{}},be=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(r){let e=r("react"),{createPortal:c}=r("react-dom"),h={panel:"M3 4h14v12H3z M8 4v12",settings:"M8 3h4l.7 2.1 2 .9 2.1-.7 2 3.4-1.5 1.7v2.2l1.5 1.7-2 3.4-2.1-.7-2 .9L12 20H8l-.7-2.1-2-.9-2.1.7-2-3.4 1.5-1.7v-2.2L1.2 8.7l2-3.4 2.1.7 2-.9z M13 11.5a3 3 0 1 1-6 0 3 3 0 0 1 6 0z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chevron:"m6 8 4 4 4-4",plus:"M10 4v12M4 10h12",archive:"M3 3h14v4H3z M4.5 7v10h11V7 M8 10.5h4"};function o({name:n}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${n}`},e.createElement("path",{d:h[n]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(n){let{Button:u,SearchInput:a,SidebarThreadCard:d,SidebarGroup:g}=n.coreUi,v="workspace",m=new Set,I=()=>v;function N(s){return m.add(s),()=>{m.delete(s)}}n.effect(()=>n.contextMenus.register({id:D.kind,target:D.kind,order:0,resolve:()=>be.map(({id:s,label:p})=>({id:s,label:v===s?`${p} (current)`:p,disabled:v===s,run(){v=s;for(let f of m)f()}}))}),"Threads: view options");let V=null,L=new Set,ne=()=>V;function oe(s){return L.add(s),()=>{L.delete(s)}}function ae(s){V=s;for(let p of L)p()}function ie({t:s,openSettings:p,settingsOpen:f,settingsShortcut:y}){let l=e.useSyncExternalStore(oe,ne),b=s("trigger");return l?c(e.createElement(u,{"aria-label":b,title:b,"aria-haspopup":"dialog","aria-expanded":f,"aria-keyshortcuts":y?.aria,onClick:()=>p()},e.createElement(o,{name:"settings"})),l):null}function de({workspaceId:s,title:p,useWorkspaceAccess:f}){let y=f(s,"session/create"),l=`New thread in ${p}`;return y?e.createElement(u,{size:"xs","aria-label":l,title:l,onClick:()=>n.uiWorkspace.startSession(s)},e.createElement(o,{name:"plus"})):null}function le({target:s,useSessionAccess:p}){if(!p(s.value.sessionId,"workspace/archiveSession"))return null;async function y(){let l=n.contextMenus.resolve(s);try{let b=()=>l.source.getSnapshot().find(w=>w.commandId==="session.archive"),x=b();if(x)l.select(x.id);else{await l.ready;let w=b();w&&l.select(w.id)}}finally{l.dispose()}}return e.createElement(u,{className:"dsh-threads-archive",size:"xs","aria-label":`Archive thread: ${s.value.displayTitle}`,title:"Archive thread",onClick:()=>{y()}},e.createElement(o,{name:"archive"}))}function ce({wide:s,useContextMenu:p,useRemoteAccess:f,useSessionAccess:y,useWorkspaceAccess:l,useSessions:b,useSessionStatus:x,useWorkspaces:w,usePanelInfo:pe}){let he=f("session/create"),A=b(t=>t),ue=x(t=>t),z=w(t=>t),ge=pe(t=>t.activePanelId),[M,me]=e.useState(""),S=e.useSyncExternalStore(N,I)==="recent",{getTriggerProps:E}=p(),P=E(D),B=A.phase==="ready"&&z.phase==="ready",k=e.useMemo(()=>se(z,A,M),[z,A,M]),T=M.trim().length>0,_=new Map(k.flatMap(t=>t.sessions.map(i=>[i.id,t.title]))),W=_.size,fe=Date.now(),C=!s,G=C?"Expand Threads":"Collapse Threads";function U(t){return e.createElement("ul",{className:S?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(i=>{let O=ge===null&&!!i.retainedBy.mainView,F=i.displayTitle||"New thread",K={kind:"session",value:{sessionId:i.id,displayTitle:F}},j=_.get(i.id)??"Other threads",ve=R(j),q=new Date(i.updatedAt),Q=i.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),$=J(i,ue.get(i.id)),H=X(i),Y=H??(Q===j?void 0:Q);return e.createElement("li",{key:i.id},e.createElement(d,{...E(K),isActive:O,"aria-current":O?"page":void 0,title:F,workspace:j,badge:ve,activity:$?e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":$.tone},$.label):e.createElement("time",{dateTime:q.toISOString(),title:q.toLocaleString()},Z(i.updatedAt,fe)),detail:Y&&e.createElement(e.Fragment,null,e.createElement(o,{name:H?"branch":"folder"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:H??i.cwd},Y)),onClick:()=>n.uiWorkspace.openSession(i.id)}),e.createElement(le,{target:K,useSessionAccess:y}))}))}return e.createElement("div",{className:"dsh-threads-frame"},e.createElement("nav",{...P,className:"dsh-threads","aria-label":"Threads","data-compact":C,onContextMenu:t=>{t.target instanceof HTMLInputElement||P.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||P.onKeyDown?.(t)}},e.createElement("style",null,re),e.createElement("div",{className:"dsh-threads-titlebar","data-window-drag":"","aria-hidden":"true"}),e.createElement("header",{className:"dsh-threads-header"},!C&&e.createElement(a,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:M,onChange:t=>me(t.currentTarget.value)}),e.createElement(u,{"data-modal-autofocus":"","data-sidebar-toggle":"","aria-label":G,title:G,"aria-expanded":s,onClick:()=>n.layout.toggleSidebar()},e.createElement(o,{name:"panel"}))),!C&&e.createElement("div",{className:"dsh-threads-body"},e.createElement("div",{className:"dsh-threads-section"},e.createElement("h2",null,T?"Search results":S?"Recently updated":"Projects"),S?he&&e.createElement(u,{size:"xs","aria-label":"New thread",title:"New thread",onClick:()=>n.uiWorkspace.startSession()},e.createElement(o,{name:"plus"})):e.createElement("span",null,B?k.length:"\u2013")),B?(S?W===0:k.length===0)?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,T?"No matching threads":"No threads yet"),T?"Try a thread title or project name.":"Your threads will appear here."):S?U(te(k)):k.map(t=>e.createElement(g,{key:`${t.id}:${T}`,open:!0,className:"dsh-threads-group",action:t.workspaceId!==void 0&&e.createElement(de,{workspaceId:t.workspaceId,title:t.title,useWorkspaceAccess:l}),label:e.createElement(e.Fragment,null,e.createElement(o,{name:"chevron"}),e.createElement(o,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},t.sessions.length>0&&U(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},s&&e.createElement("span",null,B&&`${W} ${W===1?"thread":"threads"}`),e.createElement("span",{ref:ae}))))}n.slots.inject("sidebar.workspaces",()=>n.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},ce)),n.slots.inject("settings.launcher",()=>n.slots.register({name:"settings.launcher",id:"amirreza-ui-sidebar-left",priority:-1,locale:"settings"},ie))}}}});})();
