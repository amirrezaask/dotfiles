"use strict";(()=>{var v=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle agents"},{id:"archived",title:"Archived",empty:"No archived agents"}],M=v.map(({id:a})=>a),H="amirreza-agent-kanban.columns";function he(a,e,o){return o?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&a.running===!0?"running":"idle"}function be(a){let e=new Map;for(let o of a.items)for(let i of o.sessionIds)e.has(i)||e.set(i,o);return e}function ke(a,e){let o=e.get(a.id);return o!==void 0?o.title:a.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other agents"}function U(a,e,o,i){let r=new Set(a.archivedSessionIds),l=be(a),y=we(i),I=[];for(let p of e.ids){let u=e.byId[p];if(u===void 0||u.origin==="subagent"||u.blank&&(u.retainedBy.mainView??0)===0)continue;let h=ke(u,l),d=`${h} ${u.displayTitle} ${u.cwd??""}`.toLowerCase();if(!y.every(b=>d.includes(b)))continue;let m=o.get(p),w=r.has(p);I.push({session:u,status:m,column:he(u,m,w),archived:w,project:h})}let g=new Map(v.map(({id:p})=>[p,[]]));for(let p of I)g.get(p.column)?.push(p);return v.map(p=>({...p,cards:(g.get(p.id)??[]).sort((u,h)=>h.session.updatedAt-u.session.updatedAt)}))}function ve(a){if(a===void 0||a.length!==v.length)return!1;let e=new Set(a);return e.size===v.length&&v.every(({id:o})=>e.has(o))}function ye(a){return ve(a)?[...a]:[...M]}function $(a,e){let o=new Map(a.map(i=>[i.id,i]));return e.flatMap(i=>{let r=o.get(i);return r===void 0?[]:[r]})}function q(a,e,o){let i=a.indexOf(e),r=a.indexOf(o);if(i<0||r<0||i===r)return[...a];let l=[...a];l.splice(i,1);let y=l.indexOf(o);return l.splice(y,0,e),l}function K(){try{let a=X()?.getItem(H);if(a==null)return[...M];let e=JSON.parse(a);return Array.isArray(e)?ye(e.filter(o=>typeof o=="string")):[...M]}catch{return[...M]}}function F(a){try{X()?.setItem(H,JSON.stringify(a))}catch{}}function J(a,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&a.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function Y(a){return a.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===a.cwd)?.worktree.branch}function Q(a,e){let o=Math.max(0,Math.floor((e-a)/6e4));return o<1?"Now":o<60?`${o}m`:o<1440?`${Math.floor(o/60)}h`:`${Math.floor(o/1440)}d`}function G(a){let e=a.match(/[\p{L}\p{N}]+/gu)??[],o=e.length>1?e.slice(0,2).map(r=>Array.from(r)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),i=0;for(let r of a)i=(i*31+(r.codePointAt(0)??0))%4;return{initials:o.toUpperCase(),tone:i}}function X(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function we(a){return a.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var Z=`
/*
 * The board is the whole window. The frame still owns the grid, but its left
 * navigation, right rail and bottom strip are empty by registration; pinning
 * the columns to zero also removes the collapsed rail and any drag handles
 * the frame would otherwise keep for them.
 */
html[data-amirreza-agent-kanban] [data-slot="root"] > div {
  grid-template-columns: 0 minmax(0, 1fr) 0 !important;
}

html[data-amirreza-agent-kanban] [data-sidebar-mask],
html[data-amirreza-agent-kanban] [data-shell-leading],
html[data-amirreza-agent-kanban] [data-shell-bottom] {
  display: none !important;
}

.ak-root {
  --ak-border: var(--dsw-alias-border-l1);
  --ak-muted: var(--dsw-alias-label-secondary);
  --ak-accent: var(--dsw-alias-state-business-primary);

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
  background: var(--dsw-alias-bg-base);
  color: var(--dsw-alias-label-primary);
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
  border-bottom: 0.5px solid var(--ak-border);
  background: var(--dsw-alias-bg-base);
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
  color: var(--dsw-alias-label-primary);
  font-size: 14px;
  font-weight: 500;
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
  border-radius: var(--dsw-radius-sm);
  color: var(--dsw-alias-label-secondary);
  font-size: 12px;
  transition:
    color var(--ds-transition-duration-fast) var(--ds-ease-in-out),
    background-color var(--ds-transition-duration-fast) var(--ds-ease-in-out);
}

.dsh-core-ui-button.ak-toolbar-button:hover {
  color: var(--dsw-alias-label-primary);
  background-color: var(--dsw-alias-interactive-bg-hover);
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
  border: 0.5px solid
    color-mix(in srgb, var(--dsw-alias-state-warn-primary) 45%, transparent);
  border-radius: var(--dsw-radius-sm);
  background: color-mix(in srgb, var(--dsw-alias-state-warn-primary) 10%, transparent);
  color: var(--dsw-alias-label-primary);
  font-size: 12px;
}

.ak-board {
  display: grid;
  grid-template-columns: repeat(4, minmax(260px, 1fr));
  grid-auto-rows: minmax(0, 1fr);
  align-items: stretch;
  gap: 12px;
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
  border: 0.5px solid var(--ak-border);
  border-radius: var(--dsw-radius-md);
  background: var(--dsw-alias-bg-layer-1);
  transition:
    border-color var(--ds-transition-duration-fast) var(--ds-ease-in-out),
    box-shadow var(--ds-transition-duration-fast) var(--ds-ease-in-out),
    opacity var(--ds-transition-duration-fast) var(--ds-ease-in-out);
}

.ak-column[data-dragging="true"] {
  opacity: 0.5;
}

.ak-column[data-drop-target="true"] {
  border-color: var(--ak-accent);
  box-shadow: 0 0 0 1px var(--ak-accent);
}

.ak-column-header {
  display: flex;
  flex: none;
  align-items: center;
  gap: 6px;
  min-height: 42px;
  padding: 10px 14px 8px;
  border-radius: var(--dsw-radius-md) var(--dsw-radius-md) 0 0;
  cursor: grab;
  user-select: none;
}

.ak-column-header:active {
  cursor: grabbing;
}

.ak-column-header:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary);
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
  color: var(--dsw-alias-label-primary);
  font-size: 12px;
  font-weight: 500;
  letter-spacing: 0.01em;
}

.ak-column-dot {
  width: 7px;
  height: 7px;
  border-radius: 50%;
  background: var(--ak-muted);
}

.ak-column-dot[data-column="input"] {
  background: var(--dsw-alias-state-warn-primary);
}

.ak-column-dot[data-column="running"] {
  background: var(--dsw-alias-state-business-primary);
}

.ak-column-dot[data-column="idle"] {
  background: var(--dsw-alias-state-idle-primary);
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
  border: 0.5px solid var(--ak-border);
  border-radius: var(--dsw-radius-sm);
  padding: 10px 12px;
  background: var(--dsw-alias-bg-layer-2);
  transition:
    background-color var(--ds-transition-duration-fast) var(--ds-ease-in-out),
    border-color var(--ds-transition-duration-fast) var(--ds-ease-in-out);
}

.ak-root .ak-card:hover {
  background: var(--dsw-alias-bg-layer-3);
}

.ak-root .ak-card[aria-disabled="true"] {
  cursor: default;
  opacity: 0.68;
}

.ak-root .ak-card[aria-disabled="true"]:hover {
  background: var(--dsw-alias-bg-layer-2);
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
  border: 0.5px dashed var(--dsw-alias-border-l2);
  border-radius: var(--dsw-radius-sm);
  padding: 14px 12px;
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
  color: var(--dsw-alias-label-primary);
  font-size: 14px;
  font-weight: 500;
}

/*
 * The board and the stock Conversation are separate main panels. The View
 * Transition snapshots the window around the panel switch and crossfades with
 * a small lift, so opening an agent and returning to the board read as one
 * movement. The JS side skips the transition under Reduce Motion.
 */
@keyframes ak-view-in {
  from {
    opacity: 0;
    transform: translateY(8px) scale(0.995);
  }
}

@keyframes ak-view-out {
  to {
    opacity: 0;
    transform: translateY(-8px) scale(0.995);
  }
}

::view-transition-old(root) {
  animation: ak-view-out 180ms var(--ds-ease-in-out) both;
}

::view-transition-new(root) {
  animation: ak-view-in 220ms var(--ds-ease-in-out) both;
}

::view-transition-group(root) {
  animation-duration: 220ms;
  animation-timing-function: var(--ds-ease-in-out);
}

@media (prefers-reduced-motion: reduce) {
  ::view-transition-old(root),
  ::view-transition-new(root) {
    animation: none;
  }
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
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-agent-kanban",factory(a){let e=a("react"),o={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",plus:"M10 4v12M4 10h12"};function i({name:r,size:l=16}){return e.createElement("svg",{"aria-hidden":"true",width:l,height:l,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:o[r]}))}return{inject:["slots","layout","uiWorkspace","coreUi"],apply(r){let{Button:l,SearchInput:y,SidebarThreadCard:I}=r.coreUi;function g(d){let m=document;if((window.matchMedia?.("(prefers-reduced-motion: reduce)").matches??!1)||typeof m.startViewTransition!="function"){d();return}try{let b=m.startViewTransition(()=>(d(),new Promise(x=>{window.setTimeout(x,0)})));b.ready.catch(()=>{}),b.finished.catch(()=>{})}catch{d()}}function p(){return e.createElement(l,{className:"ak-toolbar-button",size:"xs",variant:"ghost",title:"Show agents board","aria-label":"Show agents board",onClick:()=>g(()=>r.layout.selectPanel("agent-kanban"))},e.createElement(i,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board"))}function u(){return null}function h({useSessions:d,useWorkspaces:m,useSessionStatus:w,useContextMenu:b}){let x=d(n=>n),k=m(n=>n),B=w(n=>n),{getTriggerProps:R}=b(),[f,ee]=e.useState(K),[C,L]=e.useState(""),[O,z]=e.useState(null),[ne,ae]=e.useState(()=>Date.now()),[te,j]=e.useState(null),S=e.useRef(null),[re,N]=e.useState(null),D=e.useMemo(()=>U(k,x,B,C),[k,x,B,C]),oe=e.useMemo(()=>$(D,f),[D,f]),A=D.reduce((n,t)=>n+t.cards.length,0),ie=x.phase==="ready"&&(k.phase==="ready"||k.state==="error");e.useEffect(()=>{let n=window.setInterval(()=>ae(Date.now()),6e4);return()=>window.clearInterval(n)},[]);function P(n,t){let s=q(f,n,t);s.every((c,T)=>c===f[T])||(ee(s),F(s))}function E(n,t){let s=f.indexOf(n),c=f[s+t];c!==void 0&&P(n,c)}function se(n,t){S.current=t,j(t),N(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",t)}function W(){S.current=null,j(null),N(null)}function de(n,t){if(S.current!==null){if(S.current===t){N(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",N(t)}}function le(n,t){n.preventDefault();let s=n.dataTransfer.getData("text/plain"),c=S.current??f.find(T=>T===s)??null;W(),c!==null&&c!==t&&P(c,t)}function ue(n){let t;try{g(()=>{try{r.uiWorkspace.openSession(n)}catch(s){throw t=s,s}})}catch(s){t=s}return t!==void 0?(console.error("[amirreza-ui-agent-kanban] could not open the agent",t),!1):!0}function ce(){g(()=>{r.uiWorkspace.startSession(),r.layout.selectPanel(null)})}function pe(){g(()=>r.layout.selectPanel(null))}function me(n){let t=n.session.displayTitle||"Untitled agent",s=J(n.session,n.status),c=Y(n.session),T=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),V=c??T,_=new Date(n.session.updatedAt),ge=G(n.project),fe={kind:"session",value:{sessionId:n.session.id,displayTitle:t}};return e.createElement(I,{...R(fe),key:n.session.id,className:"ak-card","aria-disabled":n.archived||void 0,"aria-label":t+" in "+n.project+(n.archived?" (archived)":""),title:t,workspace:n.project,badge:ge,activity:s===void 0?e.createElement("time",{dateTime:_.toISOString(),title:_.toLocaleString()},Q(n.session.updatedAt,ne)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":s.tone},s.label),detail:V===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(i,{name:c===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:c??n.session.cwd},V)),onClick:()=>{n.archived||(ue(n.session.id)?z(null):z("Could not open this agent. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-agent-kanban":"","data-ak-mode":"board"},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(i,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"Agents"),e.createElement("span",{className:"ak-title-count"},A)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(y,{"aria-label":"Search agents",placeholder:"Search agents\u2026",value:C,onChange:n=>L(n.currentTarget.value)})),e.createElement(l,{size:"xs",className:"ak-toolbar-button","data-ak-new-agent":"",title:"Start a new agent",onClick:ce},e.createElement(i,{name:"plus"}),e.createElement("span",{className:"ak-toolbar-button-label"},"New agent")),e.createElement(l,{size:"xs",className:"ak-toolbar-button",title:"Open the current conversation",onClick:pe},e.createElement(i,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat"))),O===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,O),e.createElement(l,{size:"xs",onClick:()=>z(null)},"Dismiss")),k.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,k.error?.message??"Project names are unavailable; showing folder names instead.")):null,ie?A===0&&C.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No agents yet"),e.createElement("span",null,"Agents from every workspace appear here.")):A===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No agents match \u201C",C.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(l,{size:"xs",className:"ak-toolbar-button",onClick:()=>L("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"Agents board"},oe.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":te===n.id||void 0,"data-drop-target":re===n.id||void 0,"aria-label":n.title,onDragOver:t=>de(t,n.id),onDragLeave:t=>{let s=t.relatedTarget;s instanceof Node&&t.currentTarget.contains(s)||N(c=>c===n.id?null:c)},onDrop:t=>le(t,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:t=>se(t,n.id),onDragEnd:W,onKeyDown:t=>{t.key==="ArrowLeft"?(t.preventDefault(),E(n.id,-1)):t.key==="ArrowRight"&&(t.preventDefault(),E(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(i,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(me))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")))}r.effect(()=>{document.documentElement.setAttribute("data-amirreza-agent-kanban","");let d=document.createElement("style");return d.dataset.dshAgentKanban="",d.textContent=Z,document.head.append(d),()=>{d.remove(),document.documentElement.removeAttribute("data-amirreza-agent-kanban")}},"agent-kanban: styles"),r.effect(()=>{let d=window.setTimeout(()=>{document.querySelector("[data-sidebar-collapsed]")===null&&r.layout.toggleSidebar(),r.layout.closeRightbar()},0);return()=>{window.clearTimeout(d)}},"agent-kanban: shell takeover"),r.slots.inject("sidebar",()=>r.slots.register({name:"sidebar",priority:-100},u)),r.slots.inject("shell.leading",()=>r.slots.register({name:"shell.leading",priority:-100},u)),r.slots.inject("rightbar",()=>r.slots.register({name:"rightbar",priority:-100},u)),r.slots.inject("conversation.header.leading",()=>r.slots.register({name:"conversation.header.leading"},p)),r.slots.inject("main",()=>{let d=r.slots.register({name:"main",key:"agent-kanban"},h);try{r.layout.selectPanel("agent-kanban")}catch(m){console.error("[amirreza-ui-agent-kanban] could not select the board",m)}return d})}}}});})();
