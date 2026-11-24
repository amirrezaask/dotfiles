"use strict";(()=>{function q(r,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running??r.running)return{label:"Running",tone:"running"};if(e?.completionUnread)return{label:"Finished",tone:"finished"}}function F(r){return r.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===r.cwd)?.worktree.branch}function K(r,e){let d=Math.floor((e-r)/6e4);return d<1?"Now":d<60?`${d}m`:d<1440?`${Math.floor(d/60)}h`:`${Math.floor(d/1440)}d`}function O(r){let e=r.match(/[\p{L}\p{N}]+/gu)??[],d=e.length>1?e.slice(0,2).map(s=>Array.from(s)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),a=0;for(let s of r)a=(a*31+(s.codePointAt(0)??0))%4;return{initials:d.toUpperCase(),tone:a}}function Q(r,e){return e.updatedAt-r.updatedAt}function Y(r){return r.flatMap(e=>e.sessions).sort(Q)}function J(r,e,d){let a=new Map,s=new Map,v=new Set(r.archivedSessionIds),x=d.trim().toLowerCase().split(/\s+/u).filter(Boolean);for(let o of r.items){let i={id:`workspace:${o.workspaceId}`,title:o.title,sessions:[]};for(let l of o.sessionIds)s.set(l,i);a.set(i.id,i)}for(let o of e.ids){let i=e.byId[o];if(!i||v.has(o)||i.origin==="subagent"||i.blank&&!i.retainedBy.mainView)continue;let l=i.cwd,h=`folder:${l??""}`,u=s.get(o)??a.get(h)??{id:h,title:l?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other threads",path:l,sessions:[]},S=`${u.title} ${l??""} ${i.displayTitle}`.toLowerCase();x.every(k=>S.includes(k))&&(u.sessions.push(i),a.set(u.id,u))}return[...a.values()].flatMap(o=>o.sessions.length?(o.sessions.sort(Q),[o]):[])}var X=`.dsh-threads-frame {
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
  gap: 7px;
  min-height: 38px;
  border-top: 1px solid var(--threads-border);
  padding: 5px 13px;
  color: var(--threads-muted);
  font-size: 11px;
}
.dsh-threads[data-compact="true"] .dsh-threads-header {
  justify-content: center;
  padding-inline: 0;
  border-bottom: 0;
}
`;var D={kind:"amirreza-ui-sidebar-left.view",value:{}},de=[{id:"workspace",label:"Group by workspace"},{id:"recent",label:"Recently updated"}];window.__ModuleLoader__.load({id:"@local/amirreza-ui-sidebar-left",factory(r){let e=r("react"),d={panel:"M3 4h14v12H3z M8 4v12",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chevron:"m6 8 4 4 4-4"};function a({name:s}){return e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:`dsh-threads-${s}`},e.createElement("path",{d:d[s]}))}return{inject:["slots","layout","uiWorkspace","coreUi","contextMenus"],apply(s){let{Button:v,SearchInput:x,SidebarThreadCard:o,SidebarGroup:i}=s.coreUi,l="workspace",h=new Set,u=()=>l;function S(p){return h.add(p),()=>{h.delete(p)}}s.effect(()=>s.contextMenus.register({id:D.kind,target:D.kind,order:0,resolve:()=>de.map(({id:p,label:g})=>({id:p,label:l===p?`${g} (current)`:g,disabled:l===p,run(){l=p;for(let M of h)M()}}))}),"Threads: view options");function k({collapsed:p,drawer:g,useContextMenu:M,useSessions:Z,useSessionStatus:R,useWorkspaces:ee,usePanelInfo:te}){let T=Z(t=>t),re=R(t=>t),C=ee(t=>t),se=te(t=>t.activePanelId),[f,ne]=e.useState(""),y=e.useSyncExternalStore(S,u)==="recent",{getTriggerProps:z}=M(),L=z(D),N=T.phase==="ready"&&C.phase==="ready",m=e.useMemo(()=>J(C,T,f),[C,T,f]),b=f.trim().length>0,$=new Map(m.flatMap(t=>t.sessions.map(n=>[n.id,t.title]))),I=$.size,ae=Date.now(),w=p&&!g,c=g&&!p,j=w?"Expand Threads":"Collapse Threads",E=e.useRef(null);e.useEffect(()=>{if(!c)return;let t=document.querySelector("[data-sidebar-opener]"),n=window.requestAnimationFrame(()=>{E.current?.querySelector("[data-threads-toggle]")?.focus()});return()=>{window.cancelAnimationFrame(n),window.requestAnimationFrame(()=>{document.activeElement===document.body&&t?.focus()})}},[c]);function H(t){return e.createElement("ul",{className:y?"dsh-threads-list dsh-threads-list-flat":"dsh-threads-list"},t.map(n=>{let V=se===null&&!!n.retainedBy.mainView,W=n.displayTitle||"New thread",A=$.get(n.id)??"Other threads",oe=O(A),_=new Date(n.updatedAt),G=n.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),P=q(n,re.get(n.id)),B=F(n),U=B??(G===A?void 0:G);return e.createElement("li",{key:n.id},e.createElement(o,{...z({kind:"session",value:{sessionId:n.id,displayTitle:W}}),isActive:V,"aria-current":V?"page":void 0,title:W,workspace:A,badge:oe,activity:P?e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":P.tone},P.label):e.createElement("time",{dateTime:_.toISOString(),title:_.toLocaleString()},K(n.updatedAt,ae)),detail:U&&e.createElement(e.Fragment,null,e.createElement(a,{name:B?"branch":"folder"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:B??n.cwd},U)),onClick:()=>s.uiWorkspace.openSession(n.id)}))}))}return e.createElement("div",{ref:E,className:"dsh-threads-frame",role:c?"dialog":void 0,"aria-label":c?"Threads sidebar":void 0,"aria-modal":c||void 0,"data-shortcut-modal":c?"sidebar":void 0,onKeyDown:t=>{!c||t.key!=="Escape"||t.defaultPrevented||(t.preventDefault(),s.layout.toggleSidebar())}},e.createElement("nav",{...L,className:"dsh-threads","aria-label":"Threads","data-compact":w,onContextMenu:t=>{t.target instanceof HTMLInputElement||L.onContextMenu?.(t)},onKeyDown:t=>{t.target instanceof HTMLInputElement||L.onKeyDown?.(t)}},e.createElement("style",null,X),e.createElement("div",{className:"dsh-threads-titlebar","data-window-drag":"","aria-hidden":"true"}),e.createElement("header",{className:"dsh-threads-header"},!w&&e.createElement(x,{"aria-label":"Search threads",placeholder:"Search threads\u2026",value:f,onChange:t=>ne(t.currentTarget.value)}),e.createElement(v,{"data-threads-toggle":"","aria-label":j,title:j,"aria-expanded":!p,onClick:()=>s.layout.toggleSidebar()},e.createElement(a,{name:"panel"}))),!w&&e.createElement(e.Fragment,null,e.createElement("div",{className:"dsh-threads-body"},e.createElement("h2",{className:"dsh-threads-section"},b?"Search results":y?"Recently updated":"Projects",e.createElement("span",null,N?y?I:m.length:"\u2013")),N?m.length===0?e.createElement("div",{className:"dsh-threads-empty",role:"status"},e.createElement("strong",null,b?"No matching threads":"No threads yet"),b?"Try a thread title or project name.":"Your threads will appear here."):y?H(Y(m)):m.map(t=>e.createElement(i,{key:`${t.id}:${b}`,open:!0,className:"dsh-threads-group",label:e.createElement(e.Fragment,null,e.createElement(a,{name:"chevron"}),e.createElement(a,{name:"folder"}),e.createElement("span",{className:"dsh-threads-name",title:t.path??t.title},t.title),e.createElement("span",{className:"dsh-threads-count"},t.sessions.length))},H(t.sessions))):e.createElement("p",{className:"dsh-threads-empty",role:"status"},"Loading threads\u2026")),e.createElement("footer",{className:"dsh-threads-footer"},N&&`${I} ${I===1?"thread":"threads"}`))))}s.slots.inject("sidebar",()=>s.slots.register({name:"sidebar",id:"amirreza-ui-sidebar-left",priority:-1},k))}}}});})();
