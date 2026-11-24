"use strict";(()=>{function B(u,e,f){let a=new Map,i=new Map,m=new Set(u.archivedSessionIds),x=f.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let t of u.items){let r={id:`workspace:${t.id}`,title:t.title,sessions:[]};for(let o of t.sessionIds)i.set(o,r);a.set(r.id,r)}for(let t of e.ids){let r=e.byId[t];if(!r||m.has(t)||r.origin==="subagent"||r.blank&&!r.retainedBy.mainView)continue;let o=r.cwd,d=`folder:${o??""}`,n=i.get(t)??a.get(d)??{id:d,title:o?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:o,sessions:[]},l=`${n.title} ${o??""} ${r.displayTitle}`.toLowerCase();x.every(h=>l.includes(h))&&(n.sessions.push(r),a.set(n.id,n))}return[...a.values()].flatMap(t=>t.sessions.length?(t.sessions.sort((r,o)=>o.updatedAt-r.updatedAt),[t]):[])}var N=`.dsh-threads {
  --threads-muted: var(--dsw-alias-label-secondary, #71717a);
  --threads-border: var(--dsw-alias-border-l4, #e4e4e7);
  --threads-card: var(--dsw-alias-bg-base, Canvas);
  --threads-selected: color-mix(in srgb, var(--threads-card) 85%, currentColor 15%);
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
.dsh-threads-header {
  display: grid;
  gap: 10px;
  padding: 14px 12px 12px;
  border-bottom: 1px solid var(--threads-border);
}
.dsh-threads-identity {
  display: flex;
  align-items: center;
  gap: 9px;
  padding: 0 2px 3px;
}
.dsh-threads-mark {
  display: grid;
  place-items: center;
  width: 30px;
  height: 30px;
  flex: none;
  border-radius: 9px;
  background: var(--threads-card);
  border: 1px solid var(--threads-border);
}
.dsh-threads-search {
  position: relative;
  min-width: 0;
}
.dsh-threads-search > svg {
  position: absolute;
  inset-inline-start: 9px;
  top: 50%;
  translate: 0 -50%;
  color: var(--threads-muted);
  pointer-events: none;
}
.dsh-threads-search > input {
  min-height: 32px;
  padding-inline-start: 32px;
  border-color: var(--threads-border);
  background: var(--threads-card);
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
  margin: 2px 0 6px 14px;
  border-inline-start: 1px solid var(--threads-border);
  padding: 0 0 0 8px;
  list-style: none;
}
.dsh-threads-list .dsh-threads-row {
  min-height: 31px;
  color: var(--threads-muted);
}
.dsh-threads-list .dsh-threads-row[data-active="true"] {
  background: var(--threads-selected);
  color: var(--dsw-alias-label-primary, CanvasText);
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
  gap: 7px;
  min-height: 38px;
  border-top: 1px solid var(--threads-border);
  padding: 5px 13px;
  color: var(--threads-muted);
  font-size: 11px;
}
.dsh-threads-rail {
  display: grid;
  justify-content: center;
  gap: 4px;
  padding-block: 4px;
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(u){let e=u("react"),f={panel:"M3 4h14v12H3z M8 4v12",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",search:"M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4",thread:"M4 4h12a1 1 0 0 1 1 1v8a1 1 0 0 1-1 1H9l-4 3v-3H4a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1z",swap:"M4 7h12l-3-3 M16 13H4l3 3",chevron:"m6 8 4 4 4-4"};function a({name:i}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${i}`},e.createElement("path",{d:f[i]}))}return{inject:["slots","uiWorkspace","coreUi"],apply(i){let{Button:m,Input:x,SidebarMenuButton:t,SidebarGroup:r}=i.coreUi;function o({wide:c,expandSidebar:g,useSessions:w,useWorkspaces:j,usePanelInfo:W}){let S=w(s=>s),k=j(s=>s),$=W(s=>s.activePanelId),[v,_]=e.useState(""),C=S.phase==="ready"&&k.phase==="ready",b=e.useMemo(()=>B(k,S,v),[k,S,v]),y=v.trim().length>0,T=b.reduce((s,p)=>s+p.sessions.length,0);return c?e.createElement("nav",{className:"dsh-threads","aria-label":"Threads"},e.createElement("style",null,N),e.createElement("header",{className:"dsh-threads-header"},e.createElement("div",{className:"dsh-threads-identity"},e.createElement("span",{className:"dsh-threads-mark"},e.createElement(a,{name:"panel"})),e.createElement("strong",null,"Threads")),e.createElement("div",{className:"dsh-threads-search"},e.createElement(a,{name:"search"}),e.createElement(x,{type:"search","aria-label":"Search threads",placeholder:"Search threads\u2026",value:v,onChange:s=>_(s.currentTarget.value)}))),e.createElement("div",{className:"dsh-threads-body"},e.createElement("h2",{className:"dsh-threads-section"},y?"Search results":"Projects",e.createElement("span",null,C?b.length:"\u2013")),C?b.length===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,y?"No matching threads":"No threads yet"),y?"Try a thread title or project name.":"Start a thread to see it here."):b.map(s=>e.createElement(r,{key:`${s.id}:${y}`,open:!0,className:"dsh-threads-group",label:e.createElement(e.Fragment,null,e.createElement(a,{name:"chevron"}),e.createElement(a,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:s.path??s.title},s.title),e.createElement("span",{className:"dsh-threads-count"},s.sessions.length))},e.createElement("ul",{className:"dsh-threads-list"},s.sessions.map(p=>{let M=$===null&&!!p.retainedBy.mainView,L=p.displayTitle||"New thread";return e.createElement("li",{key:p.id},e.createElement(t,{className:"dsh-threads-row",isActive:M,"aria-current":M?"page":void 0,title:L,onClick:()=>i.uiWorkspace.openSession(p.id)},e.createElement(a,{name:"thread"}),e.createElement("span",{className:"dsh-threads-name"},L)))})))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},C&&`${T} ${T===1?"thread":"threads"}`)):e.createElement("div",{className:"dsh-threads-rail"},e.createElement("style",null,N),e.createElement(m,{"aria-label":"Open threads",title:"Open threads",onClick:g},e.createElement(a,{name:"panel"})))}let d=!1,n,l,h=new Set,P=()=>d;function z(c){return h.add(c),()=>{h.delete(c)}}function I(){let g=e.useSyncExternalStore(z,P)?"Show Threads sidebar":"Show native workspace browser";return e.createElement(m,{"aria-label":g,title:g,onClick:()=>{d=!d,d?(l?.(),l=void 0):l=n?.();for(let w of h)w()}},e.createElement(a,{name:"swap"}))}i.slots.inject("sidebar.workspaces",()=>(n=()=>i.slots.register({name:"sidebar.workspaces",id:"amirreza-ui-sidebar-left",priority:-1},o),d||(l=n()),()=>{l?.(),l=void 0,n=void 0})),i.slots.inject("sidebar.footer.action",()=>i.slots.register({name:"sidebar.footer.action",id:"amirreza-ui-sidebar-left.mode"},I))}}}});})();
