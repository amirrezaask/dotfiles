"use strict";(()=>{function q(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running??r.running)return{label:"Running",tone:"running"};if(e?.completionUnread)return{label:"Finished",tone:"finished"}}function Q(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function Y(r,e){let l=Math.floor((e-r)/6e4);return l<1?"Now":l<60?`${l}m`:l<1440?`${Math.floor(l/60)}h`:`${Math.floor(l/1440)}d`}function J(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],l=e.length>1?e.slice(0,2).map(i=>Array.from(i)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),p=0;for(let i of r)p=(p*31+(i.codePointAt(0)??0))%4;return{initials:l.toUpperCase(),tone:p}}function X(r,e){return e.updatedAt-r.updatedAt}function Z(r){return r.flatMap(e=>e.sessions).sort(X)}function R(r,e,l){let p=new Map,i=new Map,n=new Set(r.archivedSessionIds),g=l.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let o of r.items){let d={id:`workspace:${o.workspaceId}`,workspaceId:o.workspaceId,title:o.title,sessions:[]};for(let h of o.sessionIds)i.set(h,d);p.set(d.id,d)}for(let o of e.ids){let d=e.byId[o];if(!d||n.has(o)||d.origin==="subagent"||d.blank&&!d.retainedBy.mainView)continue;let h=d.cwd,m=`folder:${h??""}`,u=i.get(o)??p.get(m)??{id:m,title:h?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:h,sessions:[]},T=`${u.title} ${h??""} ${d.displayTitle}`.toLowerCase();g.every(C=>T.includes(C))&&(u.sessions.push(d),p.set(u.id,u))}return[...p.values()].flatMap(o=>!o.sessions.length&&(o.workspaceId===void 0||g.length)?[]:(o.sessions.sort(X),[o]))}var ee=`/* Keep DSH's Settings owner mounted. Only the path to our workspace slot is visible. */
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
  min-width: 0;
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
`;var $={kind:"amirreza-ui-sidebar-left.view",value:{}},fe=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(r){let e=r("react"),{createPortal:l}=r("react-dom"),p={panel:"M3 4h14v12H3z M8 4v12",settings:"M8 3h4l.7 2.1 2 .9 2.1-.7 2 3.4-1.5 1.7v2.2l1.5 1.7-2 3.4-2.1-.7-2 .9L12 20H8l-.7-2.1-2-.9-2.1.7-2-3.4 1.5-1.7v-2.2L1.2 8.7l2-3.4 2.1.7 2-.9z M13 11.5a3 3 0 1 1-6 0 3 3 0 0 1 6 0z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chevron:"m6 8 4 4 4-4",plus:"M10 4v12M4 10h12"};function i({name:n}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${n}`},e.createElement("path",{d:p[n]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(n){let{Button:g,SearchInput:o,SidebarThreadCard:d,SidebarGroup:h}=n.coreUi,m="workspace",u=new Set,T=()=>m;function C(s){return u.add(s),()=>{u.delete(s)}}n.effect(()=>n.contextMenus.register({id:$.kind,target:$.kind,order:0,resolve:()=>fe.map(({id:s,label:c})=>({id:s,label:m===s?`${c} (current)`:c,disabled:m===s,run(){m=s;for(let f of u)f()}}))}),"Threads: view options");let D=null,L=new Set,te=()=>D;function se(s){return L.add(s),()=>{L.delete(s)}}function re(s){D=s;for(let c of L)c()}function ne({t:s,openSettings:c,settingsOpen:f,settingsShortcut:y}){let b=e.useSyncExternalStore(se,te),k=s("trigger");return b?l(e.createElement(g,{"aria-label":k,title:k,"aria-haspopup":"dialog","aria-expanded":f,"aria-keyshortcuts":y?.aria,onClick:()=>c()},e.createElement(i,{name:"settings"})),b):null}function oe({workspaceId:s,title:c,useWorkspaceAccess:f}){let y=f(s,"session/create"),b=`New thread in ${c}`;return y?e.createElement(g,{size:"xs","aria-label":b,title:b,onClick:()=>n.uiWorkspace.startSession(s)},e.createElement(i,{name:"plus"})):null}function ae({wide:s,useContextMenu:c,useRemoteAccess:f,useWorkspaceAccess:y,useSessions:b,useSessionStatus:k,useWorkspaces:ie,usePanelInfo:de}){let le=f("session/create"),N=b(t=>t),pe=k(t=>t),I=ie(t=>t),ce=de(t=>t.activePanelId),[x,he]=e.useState(""),w=e.useSyncExternalStore(C,T)==="recent",{getTriggerProps:H}=c(),z=H($),A=N.phase==="ready"&&I.phase==="ready",v=e.useMemo(()=>R(I,N,x),[I,N,x]),S=x.trim().length>0,V=new Map(v.flatMap(t=>t.sessions.map(a=>[a.id,t.title]))),P=V.size,ue=Date.now(),M=!s,E=M?"Expand Threads":"Collapse Threads";function _(t){return e.createElement("ul",{className:w?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(a=>{let G=ce===null&&!!a.retainedBy.mainView,U=a.displayTitle||"New thread",B=V.get(a.id)??"Other threads",ge=J(B),O=new Date(a.updatedAt),F=a.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),W=q(a,pe.get(a.id)),j=Q(a),K=j??(F===B?void 0:F);return e.createElement("li",{key:a.id},e.createElement(d,{...H({kind:"session",value:{sessionId:a.id,displayTitle:U}}),isActive:G,"aria-current":G?"page":void 0,title:U,workspace:B,badge:ge,activity:W?e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":W.tone},W.label):e.createElement("time",{dateTime:O.toISOString(),title:O.toLocaleString()},Y(a.updatedAt,ue)),detail:K&&e.createElement(e.Fragment,null,e.createElement(i,{name:j?"branch":"folder"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:j??a.cwd},K)),onClick:()=>n.uiWorkspace.openSession(a.id)}))}))}return e.createElement("div",{className:"dsh-threads-frame"},e.createElement("nav",{...z,className:"dsh-threads","aria-label":"Threads","data-compact":M,onContextMenu:t=>{t.target instanceof HTMLInputElement||z.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||z.onKeyDown?.(t)}},e.createElement("style",null,ee),e.createElement("div",{className:"dsh-threads-titlebar","data-window-drag":"","aria-hidden":"true"}),e.createElement("header",{className:"dsh-threads-header"},!M&&e.createElement(o,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:x,onChange:t=>he(t.currentTarget.value)}),e.createElement(g,{"data-modal-autofocus":"","data-sidebar-toggle":"","aria-label":E,title:E,"aria-expanded":s,onClick:()=>n.layout.toggleSidebar()},e.createElement(i,{name:"panel"}))),!M&&e.createElement("div",{className:"dsh-threads-body"},e.createElement("div",{className:"dsh-threads-section"},e.createElement("h2",null,S?"Search results":w?"Recently updated":"Projects"),w?le&&e.createElement(g,{size:"xs","aria-label":"New thread",title:"New thread",onClick:()=>n.uiWorkspace.startSession()},e.createElement(i,{name:"plus"})):e.createElement("span",null,A?v.length:"\u2013")),A?(w?P===0:v.length===0)?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,S?"No matching threads":"No threads yet"),S?"Try a thread title or project name.":"Your threads will appear here."):w?_(Z(v)):v.map(t=>e.createElement(h,{key:`${t.id}:${S}`,open:!0,className:"dsh-threads-group",action:t.workspaceId!==void 0&&e.createElement(oe,{workspaceId:t.workspaceId,title:t.title,useWorkspaceAccess:y}),label:e.createElement(e.Fragment,null,e.createElement(i,{name:"chevron"}),e.createElement(i,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},t.sessions.length>0&&_(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},s&&e.createElement("span",null,A&&`${P} ${P===1?"thread":"threads"}`),e.createElement("span",{ref:re}))))}n.slots.inject("sidebar.workspaces",()=>n.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},ae)),n.slots.inject("settings.launcher",()=>n.slots.register({name:"settings.launcher",id:"amirreza-ui-sidebar-left",priority:-1,locale:"settings"},ne))}}}});})();
