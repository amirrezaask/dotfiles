"use strict";(()=>{function B(c,e,y){let o=new Map,a=new Map,f=new Set(c.archivedSessionIds),b=y.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let r of c.items){let t={id:`workspace:${r.id}`,title:r.title,sessions:[]};for(let i of r.sessionIds)a.set(i,t);o.set(t.id,t)}for(let r of e.ids){let t=e.byId[r];if(!t||f.has(r)||t.origin==="subagent"||t.blank&&!t.retainedBy.mainView)continue;let i=t.cwd,h=`folder:${i??""}`,d=a.get(r)??o.get(h)??{id:h,title:i?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:i,sessions:[]},v=`${d.title} ${i??""} ${t.displayTitle}`.toLowerCase();b.every(x=>v.includes(x))&&(d.sessions.push(t),o.set(d.id,d))}return[...o.values()].flatMap(r=>r.sessions.length?(r.sessions.sort((t,i)=>i.updatedAt-t.updatedAt),[r]):[])}var P=`.dsh-threads-frame {
  height: 100%;
  min-height: 0;
}
.dsh-threads {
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
  justify-content: space-between;
  gap: 9px;
  min-height: 32px;
  padding-inline-start: 2px;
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
.dsh-threads[data-compact="true"] .dsh-threads-header {
  justify-items: center;
  padding-inline: 0;
  border-bottom: 0;
}
.dsh-threads[data-compact="true"] .dsh-threads-identity {
  padding-inline-start: 0;
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(c){let e=c("react"),y={panel:"M3 4h14v12H3z M8 4v12",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",search:"M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4",thread:"M4 4h12a1 1 0 0 1 1 1v8a1 1 0 0 1-1 1H9l-4 3v-3H4a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1z",chevron:"m6 8 4 4 4-4"};function o({name:a}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${a}`},e.createElement("path",{d:y[a]}))}return{inject:["slots","layout","uiWorkspace","coreUi"],apply(a){let{Button:f,Input:b,SidebarMenuButton:r,SidebarGroup:t}=a.coreUi;function i({collapsed:h,drawer:d,useSessions:v,useWorkspaces:x,usePanelInfo:I}){let w=v(s=>s),S=x(s=>s),z=I(s=>s.activePanelId),[u,j]=e.useState(""),k=w.phase==="ready"&&S.phase==="ready",m=e.useMemo(()=>B(S,w,u),[S,w,u]),g=u.trim().length>0,C=m.reduce((s,n)=>s+n.sessions.length,0),p=h&&!d,l=d&&!h,T=p?"Expand Threads":"Collapse Threads",N=e.useRef(null);return e.useEffect(()=>{if(!l)return;let s=document.querySelector("[data-sidebar-opener]"),n=window.requestAnimationFrame(()=>{N.current?.querySelector("[data-threads-toggle]")?.focus()});return()=>{window.cancelAnimationFrame(n),window.requestAnimationFrame(()=>{document.activeElement===document.body&&s?.focus()})}},[l]),e.createElement("div",{ref:N,className:"dsh-threads-frame",role:l?"dialog":void 0,"aria-label":l?"Threads sidebar":void 0,"aria-modal":l||void 0,"data-shortcut-modal":l?"sidebar":void 0,onKeyDown:s=>{!l||s.key!=="Escape"||s.defaultPrevented||(s.preventDefault(),a.layout.toggleSidebar())}},e.createElement("nav",{className:"dsh-threads","aria-label":"Threads","data-compact":p},e.createElement("style",null,P),e.createElement("header",{className:"dsh-threads-header"},e.createElement("div",{className:"dsh-threads-identity"},!p&&e.createElement("strong",null,"Threads"),e.createElement(f,{"data-threads-toggle":"","aria-label":T,title:T,"aria-expanded":!h,onClick:()=>a.layout.toggleSidebar()},e.createElement(o,{name:"panel"}))),!p&&e.createElement("div",{className:"dsh-threads-search"},e.createElement(o,{name:"search"}),e.createElement(b,{type:"search","aria-label":"Search threads",placeholder:"Search threads\u2026",value:u,onChange:s=>j(s.currentTarget.value)}))),!p&&e.createElement(e.Fragment,null,e.createElement("div",{className:"dsh-threads-body"},e.createElement("h2",{className:"dsh-threads-section"},g?"Search results":"Projects",e.createElement("span",null,k?m.length:"\u2013")),k?m.length===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,g?"No matching threads":"No threads yet"),g?"Try a thread title or project name.":"Your threads will appear here."):m.map(s=>e.createElement(t,{key:`${s.id}:${g}`,open:!0,className:"dsh-threads-group",label:e.createElement(e.Fragment,null,e.createElement(o,{name:"chevron"}),e.createElement(o,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:s.path??s.title},s.title),e.createElement("span",{className:"dsh-threads-count"},s.sessions.length))},e.createElement("ul",{className:"dsh-threads-list"},s.sessions.map(n=>{let L=z===null&&!!n.retainedBy.mainView,M=n.displayTitle||"New thread";return e.createElement("li",{key:n.id},e.createElement(r,{className:"dsh-threads-row",isActive:L,"aria-current":L?"page":void 0,title:M,onClick:()=>a.uiWorkspace.openSession(n.id)},e.createElement(o,{name:"thread"}),e.createElement("span",{className:"dsh-threads-name"},M)))})))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},k&&`${C} ${C===1?"thread":"threads"}`))))}a.slots.inject("sidebar",()=>a.slots.register({name:"sidebar",id:"amirreza-ui-sidebar-left",priority:-1},i))}}}});})();
