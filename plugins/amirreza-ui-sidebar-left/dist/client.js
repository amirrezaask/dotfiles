"use strict";(()=>{function q(s,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running??s.running)return{label:"Running",tone:"running"};if(e?.completionUnread)return{label:"Finished",tone:"finished"}}function Q(s){return s.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===s.cwd)?.worktree.branch}function Y(s,e){let d=Math.floor((e-s)/6e4);return d<1?"Now":d<60?`${d}m`:d<1440?`${Math.floor(d/60)}h`:`${Math.floor(d/1440)}d`}function J(s){let e=s.match(/[\p{L}\p{N}]+/gu)??[],d=e.length>1?e.slice(0,2).map(l=>Array.from(l)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),p=0;for(let l of s)p=(p*31+(l.codePointAt(0)??0))%4;return{initials:d.toUpperCase(),tone:p}}function X(s,e){return e.updatedAt-s.updatedAt}function Z(s){return s.flatMap(e=>e.sessions).sort(X)}function R(s,e,d){let p=new Map,l=new Map,a=new Set(s.archivedSessionIds),y=d.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let o of s.items){let i={id:`workspace:${o.workspaceId}`,title:o.title,sessions:[]};for(let h of o.sessionIds)l.set(h,i);p.set(i.id,i)}for(let o of e.ids){let i=e.byId[o];if(!i||a.has(o)||i.origin==="subagent"||i.blank&&!i.retainedBy.mainView)continue;let h=i.cwd,g=`folder:${h??""}`,c=l.get(o)??p.get(g)??{id:g,title:h?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:h,sessions:[]},M=`${c.title} ${h??""} ${i.displayTitle}`.toLowerCase();y.every(T=>M.includes(T))&&(c.sessions.push(i),p.set(c.id,c))}return[...p.values()].flatMap(o=>o.sessions.length?(o.sessions.sort(X),[o]):[])}var ee=`/* Keep DSH's Settings owner mounted. Only the path to our workspace slot is visible. */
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
  align-items: baseline;
  justify-content: space-between;
  margin: 0 5px 7px;
  padding: 0 3px;
  color: var(--threads-muted);
  font-size: 11px;
  font-weight: 600;
  letter-spacing: 0.04em;
}
.dsh-threads-section span,
.dsh-threads-count {
  font-variant-numeric: tabular-nums;
}
.dsh-threads-group > summary {
  display: flex;
  align-items: center;
  gap: 7px;
  min-height: 32px;
  border-radius: 7px;
  padding: 3px 7px;
  color: var(--threads-muted);
  font-weight: 500;
  cursor: pointer;
  list-style: none;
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
`;var D={kind:"amirreza-ui-sidebar-left.view",value:{}},ce=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(s){let e=s("react"),{createPortal:d}=s("react-dom"),p={panel:"M3 4h14v12H3z M8 4v12",settings:"M8 3h4l.7 2.1 2 .9 2.1-.7 2 3.4-1.5 1.7v2.2l1.5 1.7-2 3.4-2.1-.7-2 .9L12 20H8l-.7-2.1-2-.9-2.1.7-2-3.4 1.5-1.7v-2.2L1.2 8.7l2-3.4 2.1.7 2-.9z M13 11.5a3 3 0 1 1-6 0 3 3 0 0 1 6 0z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chevron:"m6 8 4 4 4-4"};function l({name:a}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${a}`},e.createElement("path",{d:p[a]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(a){let{Button:y,SearchInput:o,SidebarThreadCard:i,SidebarGroup:h}=a.coreUi,g="workspace",c=new Set,M=()=>g;function T(r){return c.add(r),()=>{c.delete(r)}}a.effect(()=>a.contextMenus.register({id:D.kind,target:D.kind,order:0,resolve:()=>ce.map(({id:r,label:u})=>({id:r,label:g===r?`${u} (current)`:u,disabled:g===r,run(){g=r;for(let m of c)m()}}))}),"Threads: view options");let H=null,C=new Set,te=()=>H;function se(r){return C.add(r),()=>{C.delete(r)}}function re(r){H=r;for(let u of C)u()}function ne({t:r,openSettings:u,settingsOpen:m,settingsShortcut:L}){let b=e.useSyncExternalStore(se,te),v=r("trigger");return b?d(e.createElement(y,{"aria-label":v,title:v,"aria-haspopup":"dialog","aria-expanded":m,"aria-keyshortcuts":L?.aria,onClick:()=>u()},e.createElement(l,{name:"settings"})),b):null}function ae({wide:r,useContextMenu:u,useSessions:m,useSessionStatus:L,useWorkspaces:b,usePanelInfo:v}){let N=m(t=>t),oe=L(t=>t),I=b(t=>t),ie=v(t=>t.activePanelId),[w,de]=e.useState(""),x=e.useSyncExternalStore(T,M)==="recent",{getTriggerProps:V}=u(),P=V(D),z=N.phase==="ready"&&I.phase==="ready",f=e.useMemo(()=>R(I,N,w),[I,N,w]),S=w.trim().length>0,W=new Map(f.flatMap(t=>t.sessions.map(n=>[n.id,t.title]))),A=W.size,le=Date.now(),k=!r,E=k?"Expand Threads":"Collapse Threads";function _(t){return e.createElement("ul",{className:x?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(n=>{let G=ie===null&&!!n.retainedBy.mainView,U=n.displayTitle||"New thread",j=W.get(n.id)??"Other threads",pe=J(j),O=new Date(n.updatedAt),F=n.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),B=q(n,oe.get(n.id)),$=Q(n),K=$??(F===j?void 0:F);return e.createElement("li",{key:n.id},e.createElement(i,{...V({kind:"session",value:{sessionId:n.id,displayTitle:U}}),isActive:G,"aria-current":G?"page":void 0,title:U,workspace:j,badge:pe,activity:B?e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":B.tone},B.label):e.createElement("time",{dateTime:O.toISOString(),title:O.toLocaleString()},Y(n.updatedAt,le)),detail:K&&e.createElement(e.Fragment,null,e.createElement(l,{name:$?"branch":"folder"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:$??n.cwd},K)),onClick:()=>a.uiWorkspace.openSession(n.id)}))}))}return e.createElement("div",{className:"dsh-threads-frame"},e.createElement("nav",{...P,className:"dsh-threads","aria-label":"Threads","data-compact":k,onContextMenu:t=>{t.target instanceof HTMLInputElement||P.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||P.onKeyDown?.(t)}},e.createElement("style",null,ee),e.createElement("div",{className:"dsh-threads-titlebar","data-window-drag":"","aria-hidden":"true"}),e.createElement("header",{className:"dsh-threads-header"},!k&&e.createElement(o,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:w,onChange:t=>de(t.currentTarget.value)}),e.createElement(y,{"data-modal-autofocus":"","data-sidebar-toggle":"","aria-label":E,title:E,"aria-expanded":r,onClick:()=>a.layout.toggleSidebar()},e.createElement(l,{name:"panel"}))),!k&&e.createElement("div",{className:"dsh-threads-body"},e.createElement("h2",{className:"dsh-threads-section"},S?"Search results":x?"Recently updated":"Projects",e.createElement("span",null,z?x?A:f.length:"\u2013")),z?f.length===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,S?"No matching threads":"No threads yet"),S?"Try a thread title or project name.":"Your threads will appear here."):x?_(Z(f)):f.map(t=>e.createElement(h,{key:`${t.id}:${S}`,open:!0,className:"dsh-threads-group",label:e.createElement(e.Fragment,null,e.createElement(l,{name:"chevron"}),e.createElement(l,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},_(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},r&&e.createElement("span",null,z&&`${A} ${A===1?"thread":"threads"}`),e.createElement("span",{ref:re}))))}a.slots.inject("sidebar.workspaces",()=>a.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},ae)),a.slots.inject("settings.launcher",()=>a.slots.register({name:"settings.launcher",id:"amirreza-ui-sidebar-left",priority:-1,locale:"settings"},ne))}}}});})();
