"use strict";(()=>{function $(d,e){return e.updatedAt-d.updatedAt}function j(d){return d.flatMap(e=>e.sessions).sort($)}function A(d,e,v){let i=new Map,s=new Map,w=new Set(d.archivedSessionIds),x=v.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let r of d.items){let a={id:`workspace:${r.id}`,title:r.title,sessions:[]};for(let n of r.sessionIds)s.set(n,a);i.set(a.id,a)}for(let r of e.ids){let a=e.byId[r];if(!a||w.has(r)||a.origin==="subagent"||a.blank&&!a.retainedBy.mainView)continue;let n=a.cwd,h=`folder:${n??""}`,c=s.get(r)??i.get(h)??{id:h,title:n?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:n,sessions:[]},S=`${c.title} ${n??""} ${a.displayTitle}`.toLowerCase();x.every(k=>S.includes(k))&&(c.sessions.push(a),i.set(c.id,c))}return[...i.values()].flatMap(r=>r.sessions.length?(r.sessions.sort($),[r]):[])}var W=`.dsh-threads-frame {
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
.dsh-threads-list-flat {
  margin-inline-start: 0;
  border-inline-start: 0;
  padding-inline-start: 0;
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
`;var I={kind:"amirreza-ui-sidebar-left.view",value:{}},O=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(d){let e=d("react"),v={panel:"M3 4h14v12H3z M8 4v12",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",search:"M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4",thread:"M4 4h12a1 1 0 0 1 1 1v8a1 1 0 0 1-1 1H9l-4 3v-3H4a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1z",chevron:"m6 8 4 4 4-4"};function i({name:s}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${s}`},e.createElement("path",{d:v[s]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(s){let{Button:w,Input:x,SidebarMenuButton:r,SidebarGroup:a}=s.coreUi,n="workspace",h=new Set,c=()=>n;function S(o){return h.add(o),()=>{h.delete(o)}}s.effect(()=>s.contextMenus.register({id:I.kind,target:I.kind,order:0,resolve:()=>O.map(({id:o,label:u})=>({id:o,label:n===o?`${u} (current)`:u,disabled:n===o,run(){n=o;for(let M of h)M()}}))}),"Threads: view options");function k({collapsed:o,drawer:u,useContextMenu:M,useSessions:V,useWorkspaces:G,usePanelInfo:_}){let T=V(t=>t),C=G(t=>t),q=_(t=>t.activePanelId),[f,U]=e.useState(""),y=e.useSyncExternalStore(S,c)==="recent",{getTriggerProps:F}=M(),L=F(I),N=T.phase==="ready"&&C.phase==="ready",m=e.useMemo(()=>A(C,T,f),[C,T,f]),b=f.trim().length>0,P=m.reduce((t,l)=>t+l.sessions.length,0),g=o&&!u,p=u&&!o,B=g?"Expand Threads":"Collapse Threads",D=e.useRef(null);e.useEffect(()=>{if(!p)return;let t=document.querySelector("[data-sidebar-opener]"),l=window.requestAnimationFrame(()=>{D.current?.querySelector("[data-threads-toggle]")?.focus()});return()=>{window.cancelAnimationFrame(l),window.requestAnimationFrame(()=>{document.activeElement===document.body&&t?.focus()})}},[p]);function z(t){return e.createElement("ul",{className:y?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(l=>{let H=q===null&&!!l.retainedBy.mainView,E=l.displayTitle||"New thread";return e.createElement("li",{key:l.id},e.createElement(r,{className:"dsh-threads-row",isActive:H,"aria-current":H?"page":void 0,title:E,onClick:()=>s.uiWorkspace.openSession(l.id)},e.createElement(i,{name:"thread"}),e.createElement("span",{className:"dsh-threads-name"},E)))}))}return e.createElement("div",{ref:D,className:"dsh-threads-frame",role:p?"dialog":void 0,"aria-label":p?"Threads sidebar":void 0,"aria-modal":p||void 0,"data-shortcut-modal":p?"sidebar":void 0,onKeyDown:t=>{!p||t.key!=="Escape"||t.defaultPrevented||(t.preventDefault(),s.layout.toggleSidebar())}},e.createElement("nav",{...L,className:"dsh-threads","aria-label":"Threads","data-compact":g,onContextMenu:t=>{t.target instanceof HTMLInputElement||L.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||L.onKeyDown?.(t)}},e.createElement("style",null,W),e.createElement("header",{className:"dsh-threads-header"},e.createElement("div",{className:"dsh-threads-identity"},!g&&e.createElement("strong",null,"Threads"),e.createElement(w,{"data-threads-toggle":"","aria-label":B,title:B,"aria-expanded":!o,onClick:()=>s.layout.toggleSidebar()},e.createElement(i,{name:"panel"}))),!g&&e.createElement("div",{className:"dsh-threads-search"},e.createElement(i,{name:"search"}),e.createElement(x,{type:"search","aria-label":"Search threads",placeholder:"Search threads\u2026",value:f,onChange:t=>U(t.currentTarget.value)}))),!g&&e.createElement(e.Fragment,null,e.createElement("div",{className:"dsh-threads-body"},e.createElement("h2",{className:"dsh-threads-section"},b?"Search results":y?"Recently updated":"Projects",e.createElement("span",null,N?y?P:m.length:"\u2013")),N?m.length===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,b?"No matching threads":"No threads yet"),b?"Try a thread title or project name.":"Your threads will appear here."):y?z(j(m)):m.map(t=>e.createElement(a,{key:`${t.id}:${b}`,open:!0,className:"dsh-threads-group",label:e.createElement(e.Fragment,null,e.createElement(i,{name:"chevron"}),e.createElement(i,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},z(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},N&&`${P} ${P===1?"thread":"threads"}`))))}s.slots.inject("sidebar",()=>s.slots.register({name:"sidebar",id:"amirreza-ui-sidebar-left",priority:-1},k))}}}});})();
