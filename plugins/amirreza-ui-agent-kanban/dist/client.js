"use strict";(()=>{var h=[{id:"input",title:"Needs input",empty:"Nothing waiting"},{id:"running",title:"Running",empty:"Nothing running"},{id:"idle",title:"Idle",empty:"No idle agents"},{id:"archived",title:"Archived",empty:"No archived agents"}],T=h.map(({id:a})=>a),H="amirreza-agent-kanban.columns";function ge(a,e,o){return o?"archived":e?.pendingInteraction!==void 0?"input":e?.running===!0||e?.running===void 0&&a.running===!0?"running":"idle"}function he(a){let e=new Map;for(let o of a.items)for(let i of o.sessionIds)e.has(i)||e.set(i,o);return e}function fe(a,e){let o=e.get(a.id);return o!==void 0?o.title:a.cwd?.split(/[/\\]/u).filter(Boolean).at(-1)??"Other agents"}function U(a,e,o,i){let r=new Set(a.archivedSessionIds),s=he(a),f=ye(i),C=[];for(let d of e.ids){let c=e.byId[d];if(c===void 0||c.origin==="subagent"||c.blank&&(c.retainedBy.mainView??0)===0)continue;let l=fe(c,s),b=`${l} ${c.displayTitle} ${c.cwd??""}`.toLowerCase();if(!f.every(k=>b.includes(k)))continue;let N=o.get(d),I=r.has(d);C.push({session:c,status:N,column:ge(c,N,I),archived:I,project:l})}let S=new Map(h.map(({id:d})=>[d,[]]));for(let d of C)S.get(d.column)?.push(d);return h.map(d=>({...d,cards:(S.get(d.id)??[]).sort((c,l)=>l.session.updatedAt-c.session.updatedAt)}))}function be(a){if(a===void 0||a.length!==h.length)return!1;let e=new Set(a);return e.size===h.length&&h.every(({id:o})=>e.has(o))}function ke(a){return be(a)?[...a]:[...T]}function V(a,e){let o=new Map(a.map(i=>[i.id,i]));return e.flatMap(i=>{let r=o.get(i);return r===void 0?[]:[r]})}function $(a,e,o){let i=a.indexOf(e),r=a.indexOf(o);if(i<0||r<0||i===r)return[...a];let s=[...a];s.splice(i,1);let f=s.indexOf(o);return s.splice(f,0,e),s}function q(){try{let a=G()?.getItem(H);if(a==null)return[...T];let e=JSON.parse(a);return Array.isArray(e)?ke(e.filter(o=>typeof o=="string")):[...T]}catch{return[...T]}}function K(a){try{G()?.setItem(H,JSON.stringify(a))}catch{}}function F(a,e){switch(e?.pendingInteraction?.kind){case"approval":return{label:"Approval",tone:"warning"};case"plan-review":return{label:"Review",tone:"warning"};case"question":return{label:"Question",tone:"warning"}}if(e?.running===!0||e?.running===void 0&&a.running===!0)return{label:"Running",tone:"running"};if(e?.completionUnread===!0)return{label:"Finished",tone:"finished"}}function J(a){return a.projectionValues?.worktree?.findLast(({worktree:e})=>e.path===a.cwd)?.worktree.branch}function Q(a,e){let o=Math.max(0,Math.floor((e-a)/6e4));return o<1?"Now":o<60?`${o}m`:o<1440?`${Math.floor(o/60)}h`:`${Math.floor(o/1440)}d`}function Y(a){let e=a.match(/[\p{L}\p{N}]+/gu)??[],o=e.length>1?e.slice(0,2).map(r=>Array.from(r)[0]).join(""):Array.from(e[0]??"\u2013").slice(0,2).join(""),i=0;for(let r of a)i=(i*31+(r.codePointAt(0)??0))%4;return{initials:o.toUpperCase(),tone:i}}function G(){try{return typeof window>"u"?void 0:window.localStorage}catch{return}}function ye(a){return a.trim().toLowerCase().split(/\s+/u).filter(Boolean)}var X=`:root {
  --ak-border: var(--dsw-alias-border-l1, #e4e4e7);
  --ak-muted: var(--dsw-alias-label-secondary, #71717a);
  --ak-hover: var(--dsw-alias-interactive-bg-hover, rgb(0 0 0 / 5%));
  --ak-accent: var(--dsw-alias-brand-primary, #6d96dc);
}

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

`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-agent-kanban",factory(a){let e=a("react"),o={board:"M3 3h4v14H3z M8 3h4v9H8z M13 3h4v11h-4z",branch:"M6 7v6m8-5v1a5 5 0 0 1-5 5H8 M6 7a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm0 10a2 2 0 1 0 0-4 2 2 0 0 0 0 4zm8-9a2 2 0 1 0 0-4 2 2 0 0 0 0 4z",chat:"M3 4h14v9H8l-3 3v-3H3z",folder:"M2 6a1 1 0 0 1 1-1h5l2 2h7a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1z",grip:"M8 6h.01 M8 10h.01 M8 14h.01 M12 6h.01 M12 10h.01 M12 14h.01",plus:"M10 4v12M4 10h12"};function i({name:r,size:s=16}){return e.createElement("svg",{"aria-hidden":"true",width:s,height:s,viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round",strokeLinejoin:"round",className:"ak-icon"},e.createElement("path",{d:o[r]}))}return{inject:["slots","layout","uiWorkspace","coreUi"],apply(r){let{Button:s,SearchInput:f,SidebarThreadCard:C}=r.coreUi;function S(){return e.createElement(s,{className:"ak-toolbar-button",size:"xs",variant:"ghost",title:"Show agents board","aria-label":"Show agents board",onClick:()=>r.layout.selectPanel("agent-kanban")},e.createElement(i,{name:"board"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Board"))}function d(){return null}function c({useSessions:l,useWorkspaces:b,useSessionStatus:N,useContextMenu:I}){let k=l(n=>n),g=b(n=>n),D=N(n=>n),{getTriggerProps:Z}=I(),[m,R]=e.useState(q),[y,B]=e.useState(""),[L,M]=e.useState(null),[ee,ne]=e.useState(()=>Date.now()),[ae,O]=e.useState(null),v=e.useRef(null),[te,x]=e.useState(null),z=e.useMemo(()=>U(g,k,D,y),[g,k,D,y]),re=e.useMemo(()=>V(z,m),[z,m]),A=z.reduce((n,t)=>n+t.cards.length,0),oe=k.phase==="ready"&&(g.phase==="ready"||g.state==="error");e.useEffect(()=>{let n=window.setInterval(()=>ne(Date.now()),6e4);return()=>window.clearInterval(n)},[]);function j(n,t){let p=$(m,n,t);p.every((u,w)=>u===m[w])||(R(p),K(p))}function E(n,t){let p=m.indexOf(n),u=m[p+t];u!==void 0&&j(n,u)}function ie(n,t){v.current=t,O(t),x(null),n.dataTransfer.effectAllowed="move",n.dataTransfer.setData("text/plain",t)}function P(){v.current=null,O(null),x(null)}function se(n,t){if(v.current!==null){if(v.current===t){x(null);return}n.preventDefault(),n.dataTransfer.dropEffect="move",x(t)}}function de(n,t){n.preventDefault();let p=n.dataTransfer.getData("text/plain"),u=v.current??m.find(w=>w===p)??null;P(),u!==null&&u!==t&&j(u,t)}function le(n){try{r.uiWorkspace.openSession(n)}catch(t){return console.error("[amirreza-ui-agent-kanban] could not open the agent",t),!1}return!0}function ue(){r.layout.selectPanel(null)}function pe(n){let t=n.session.displayTitle||"Untitled agent",p=F(n.session,n.status),u=J(n.session),w=n.session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1),W=u??w,_=new Date(n.session.updatedAt),ce=Y(n.project),me={kind:"session",value:{sessionId:n.session.id,displayTitle:t}};return e.createElement(C,{...Z(me),key:n.session.id,className:"ak-card","aria-disabled":n.archived||void 0,"aria-label":t+" in "+n.project+(n.archived?" (archived)":""),title:t,workspace:n.project,badge:ce,activity:p===void 0?e.createElement("time",{dateTime:_.toISOString(),title:_.toLocaleString()},Q(n.session.updatedAt,ee)):e.createElement("span",{className:"dsh-core-ui-thread-status","data-tone":p.tone},p.label),detail:W===void 0?void 0:e.createElement(e.Fragment,null,e.createElement(i,{name:u===void 0?"folder":"branch"}),e.createElement("span",{className:"dsh-core-ui-thread-text",title:u??n.session.cwd},W)),onClick:()=>{n.archived||(le(n.session.id)?M(null):M("Could not open this agent. Try again."))}})}return e.createElement("div",{className:"ak-root","data-amirreza-agent-kanban":"","data-ak-mode":"board"},e.createElement("div",{className:"ak-main"},e.createElement("header",{className:"ak-toolbar"},e.createElement("div",{className:"ak-heading"},e.createElement("span",{className:"ak-heading-icon","aria-hidden":"true"},e.createElement(i,{name:"board",size:18})),e.createElement("h1",{className:"ak-title"},"Agents"),e.createElement("span",{className:"ak-title-count"},A)),e.createElement("div",{className:"ak-toolbar-spacer"}),e.createElement("div",{className:"ak-search"},e.createElement(f,{"aria-label":"Search agents",placeholder:"Search agents\u2026",value:y,onChange:n=>B(n.currentTarget.value)})),e.createElement(s,{size:"xs",className:"ak-toolbar-button","data-ak-new-agent":"",title:"Start a new agent",onClick:()=>r.uiWorkspace.startSession()},e.createElement(i,{name:"plus"}),e.createElement("span",{className:"ak-toolbar-button-label"},"New agent")),e.createElement(s,{size:"xs",className:"ak-toolbar-button",title:"Open the current conversation",onClick:ue},e.createElement(i,{name:"chat"}),e.createElement("span",{className:"ak-toolbar-button-label"},"Chat"))),L===null?null:e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,L),e.createElement(s,{size:"xs",onClick:()=>M(null)},"Dismiss")),g.state==="error"?e.createElement("div",{className:"ak-notice",role:"alert"},e.createElement("span",null,g.error?.message??"Project names are unavailable; showing folder names instead.")):null,oe?A===0&&y.trim()===""?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No agents yet"),e.createElement("span",null,"Agents from every workspace appear here.")):A===0?e.createElement("div",{className:"ak-state",role:"status"},e.createElement("strong",null,"No agents match \u201C",y.trim(),"\u201D"),e.createElement("span",null,"Try another title, project, or path."),e.createElement(s,{size:"xs",className:"ak-toolbar-button",onClick:()=>B("")},"Clear search")):e.createElement("div",{className:"ak-board",role:"region","aria-label":"Agents board"},re.map(n=>e.createElement("section",{key:n.id,className:"ak-column","data-column":n.id,"data-dragging":ae===n.id||void 0,"data-drop-target":te===n.id||void 0,"aria-label":n.title,onDragOver:t=>se(t,n.id),onDragLeave:t=>{let p=t.relatedTarget;p instanceof Node&&t.currentTarget.contains(p)||x(u=>u===n.id?null:u)},onDrop:t=>de(t,n.id)},e.createElement("header",{className:"ak-column-header",draggable:!0,tabIndex:0,title:"Drag to reorder; use the arrow keys when focused","aria-keyshortcuts":"ArrowLeft ArrowRight",onDragStart:t=>ie(t,n.id),onDragEnd:P,onKeyDown:t=>{t.key==="ArrowLeft"?(t.preventDefault(),E(n.id,-1)):t.key==="ArrowRight"&&(t.preventDefault(),E(n.id,1))}},e.createElement("span",{className:"ak-column-grip","aria-hidden":"true"},e.createElement(i,{name:"grip",size:14})),e.createElement("span",{className:"ak-column-name"},e.createElement("span",{className:"ak-column-dot","data-column":n.id,"aria-hidden":"true"}),n.title),e.createElement("span",{className:"ak-column-count"},n.cards.length)),e.createElement("div",{className:"ak-column-cards"},n.cards.length===0?e.createElement("p",{className:"ak-column-empty"},n.empty):n.cards.map(pe))))):e.createElement("div",{className:"ak-state",role:"status"},"Loading board\u2026")))}r.effect(()=>{document.documentElement.setAttribute("data-amirreza-agent-kanban","");let l=document.createElement("style");return l.dataset.dshAgentKanban="",l.textContent=X,document.head.append(l),()=>{l.remove(),document.documentElement.removeAttribute("data-amirreza-agent-kanban")}},"agent-kanban: styles"),r.effect(()=>{let l=window.setTimeout(()=>{document.querySelector("[data-sidebar-collapsed]")===null&&r.layout.toggleSidebar(),r.layout.closeRightbar()},0);return()=>{window.clearTimeout(l)}},"agent-kanban: shell takeover"),r.slots.inject("sidebar",()=>r.slots.register({name:"sidebar",priority:-100},d)),r.slots.inject("shell.leading",()=>r.slots.register({name:"shell.leading",priority:-100},d)),r.slots.inject("rightbar",()=>r.slots.register({name:"rightbar",priority:-100},d)),r.slots.inject("conversation.header.leading",()=>r.slots.register({name:"conversation.header.leading"},S)),r.slots.inject("main",()=>{let l=r.slots.register({name:"main",key:"agent-kanban"},c);try{r.layout.selectPanel("agent-kanban")}catch(b){console.error("[amirreza-ui-agent-kanban] could not select the board",b)}return l})}}}});})();
