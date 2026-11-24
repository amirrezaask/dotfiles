(()=>{function u(e){function l({className:r="",type:a="button",variant:o="ghost",size:i="icon-sm",...t}){return e.createElement("button",{...t,type:a,"data-slot":"button","data-variant":o,"data-size":i,className:`dsh-core-ui-button ${r}`})}function d({className:r="",type:a="text",...o}){return e.createElement("input",{...o,type:a,"data-slot":"input",className:`dsh-core-ui-input ${r}`})}function n(r){return e.createElement("span",{className:"dsh-core-ui-search"},e.createElement("svg",{"aria-hidden":"true",width:"16",height:"16",viewBox:"0 0 20 20",fill:"none",stroke:"currentColor",strokeWidth:"1.5",strokeLinecap:"round"},e.createElement("path",{d:"M8.5 14a5.5 5.5 0 1 0 0-11 5.5 5.5 0 0 0 0 11z M13 13l4 4"})),e.createElement(d,{...r,type:"search"}))}function h({className:r="",initialFocusRef:a,onDismiss:o,...i}){let t=e.useRef(null);return e.useLayoutEffect(()=>{let s=t.current;return s?.showModal(),a?.current?.focus(),()=>{s?.close()}},[a]),e.createElement("dialog",{...i,ref:t,role:"dialog","aria-modal":"true",className:`dsh-core-ui-dialog ${r}`,"data-dsh-animate-in":"dialog",onCancel:s=>{s.preventDefault(),o()},onClick:s=>{s.target===s.currentTarget&&o()}})}function b({trigger:r,children:a}){let o=e.useId();return e.createElement(e.Fragment,null,e.createElement(l,{popoverTarget:o,variant:"secondary",size:"xs"},r),e.createElement("div",{id:o,popover:"auto",className:"dsh-core-ui-popover","data-dsh-animate-in":"popover"},a))}function p({className:r="",type:a="button",isActive:o=!1,...i}){return e.createElement("button",{...i,type:a,"data-slot":"sidebar-menu-button","data-active":o,className:`dsh-core-ui-sidebar-menu-button ${r}`})}function m({title:r,workspace:a,badge:o,activity:i,detail:t,className:s="",...g}){return e.createElement(p,{...g,title:r,className:`dsh-core-ui-thread-card ${s}`},e.createElement("span",{className:"dsh-core-ui-thread-meta"},e.createElement("span",{className:"dsh-core-ui-thread-mark","data-tone":o.tone,"aria-hidden":"true"},o.initials),e.createElement("span",{className:"dsh-core-ui-thread-text"},a),i),e.createElement("span",{className:"dsh-core-ui-thread-text dsh-core-ui-thread-title"},r),t&&e.createElement("span",{className:"dsh-core-ui-thread-detail"},t))}function v({label:r,action:a,children:o,...i}){let t=e.createElement("details",{...i,"data-slot":"sidebar-group","data-dsh-animate-in":"disclosure"},e.createElement("summary",null,r),e.createElement("div",{"data-dsh-disclosure-content":""},o));return a?e.createElement("div",{className:"dsh-core-ui-group-with-action"},t,e.createElement("div",{className:"dsh-core-ui-group-action"},a)):t}return{Button:l,Input:d,SearchInput:n,Dialog:h,Popover:b,SidebarMenuButton:p,SidebarThreadCard:m,SidebarGroup:v}}var c=`.dsh-core-ui-button {
  appearance: none;
  display: inline-flex;
  flex: none;
  align-items: center;
  justify-content: center;
  white-space: nowrap;
  border: 0;
  border-radius: var(--dsw-radius-sm, 6px);
  background: transparent;
  color: inherit;
  cursor: pointer;
  font: inherit;
  pointer-events: auto;
}
.dsh-core-ui-button[data-variant="secondary"],
.dsh-core-ui-button:hover {
  background: var(--dsw-alias-interactive-bg-hover);
}
.dsh-core-ui-button[data-variant="secondary"]:hover {
  background: var(--dsw-alias-interactive-bg-active, var(--dsw-alias-interactive-bg-hover));
}
.dsh-core-ui-button[data-size="icon-sm"] {
  width: 32px;
  height: 32px;
  padding: 0;
}
.dsh-core-ui-button[data-size="xs"] {
  min-height: 24px;
  gap: 4px;
  padding: 2px 6px;
}
.dsh-core-ui-button:disabled,
.dsh-core-ui-input:disabled {
  cursor: not-allowed;
  opacity: 0.5;
}
.dsh-core-ui-button:focus-visible,
.dsh-core-ui-input:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary);
  outline-offset: -2px;
}
.dsh-core-ui-input {
  box-sizing: border-box;
  min-width: 0;
  width: 100%;
  border: 1px solid var(--dsw-alias-border-l4);
  border-radius: var(--dsw-radius-sm, 6px);
  background: transparent;
  color: inherit;
  font: inherit;
  padding: 4px 12px;
}
.dsh-core-ui-input::placeholder {
  color: var(--dsw-alias-label-secondary);
}
.dsh-core-ui-dialog {
  box-sizing: border-box;
  margin: auto;
  padding: 0;
  border: 1px solid var(--dsw-alias-border-l4);
  border-radius: 16px;
  background: var(--dsw-alias-bg-base);
  color: var(--dsw-alias-label-primary);
  font: inherit;
  pointer-events: auto;
}
.dsh-core-ui-dialog::backdrop {
  background: var(--dsw-alias-bg-mask-1);
}
.dsh-core-ui-popover {
  position: fixed;
  position-anchor: auto;
  top: 12px;
  right: 12px;
  bottom: max(12px, calc(anchor(top, 24px) + 6px));
  left: max(12px, min(anchor(left, 12px), calc(100% - 252px)));
  align-self: end;
  justify-self: start;
  width: max-content;
  max-width: min(240px, calc(100% - 24px));
  box-sizing: border-box;
  margin: 0;
  padding: 6px 10px;
  border: 1px solid var(--dsw-alias-border-l1);
  border-radius: var(--dsw-radius-lg);
  background: var(--dsw-specific-menu);
  backdrop-filter: var(--dsw-menu-backdrop-filter);
  box-shadow: var(--dsw-elevation-prominent);
  color: var(--dsw-alias-label-secondary);
  font-size: 12px;
  line-height: 20px;
  pointer-events: auto;
}
.dsh-core-ui-sidebar-menu-button {
  display: flex;
  align-items: center;
  gap: 8px;
  width: 100%;
  min-width: 0;
  min-height: 32px;
  border: 0;
  border-radius: var(--dsw-radius-sm, 6px);
  padding: 4px 8px;
  background: transparent;
  color: inherit;
  text-align: start;
  font: inherit;
  cursor: pointer;
}
.dsh-core-ui-sidebar-menu-button:hover,
.dsh-core-ui-sidebar-menu-button[data-active="true"] {
  background: var(--dsw-alias-interactive-bg-hover);
  color: var(--dsw-alias-label-primary);
}
.dsh-core-ui-sidebar-menu-button[data-active="true"] {
  font-weight: 500;
}
.dsh-core-ui-sidebar-menu-button:focus-visible {
  outline: 2px solid var(--dsw-alias-state-business-primary);
  outline-offset: -2px;
}
.dsh-core-ui-search {
  position: relative;
  flex: 1;
  min-width: 0;
}
.dsh-core-ui-search > svg {
  position: absolute;
  inset-inline-start: 9px;
  top: 50%;
  translate: 0 -50%;
  color: var(--dsw-alias-label-secondary, #71717a);
  pointer-events: none;
}
.dsh-core-ui-search > input {
  min-height: 32px;
  padding-inline-start: 32px;
  border-color: var(--dsw-alias-border-l4, #e4e4e7);
  background: var(--dsw-alias-bg-base, Canvas);
}
.dsh-core-ui-thread-card {
  display: grid;
  align-content: center;
  gap: 2px;
  min-height: 54px;
  border: 1px solid transparent;
  border-radius: 12px;
  padding: 6px 7px;
  color: var(--dsw-alias-label-primary, CanvasText);
}
.dsh-core-ui-thread-card[data-active="true"] {
  border-color: color-mix(in srgb, var(--dsw-alias-border-l4, #e4e4e7), transparent 45%);
  background: color-mix(
    in srgb,
    var(--dsw-alias-bg-base, Canvas) 89%,
    var(--dsw-alias-label-primary, CanvasText)
  );
}
.dsh-core-ui-thread-meta,
.dsh-core-ui-thread-detail {
  display: flex;
  align-items: center;
  gap: 6px;
  min-width: 0;
  color: var(--dsw-alias-label-secondary, #71717a);
  font-size: 11px;
  font-weight: 400;
}
.dsh-core-ui-thread-meta time {
  font-variant-numeric: tabular-nums;
}
.dsh-core-ui-thread-mark {
  --workspace-color: #8b7bea;
  display: grid;
  place-items: center;
  flex: none;
  width: 16px;
  height: 14px;
  border-radius: 3px;
  background: color-mix(in srgb, var(--workspace-color) 23%, var(--dsw-alias-bg-base, Canvas));
  color: color-mix(in srgb, var(--workspace-color) 55%, var(--dsw-alias-label-primary, CanvasText));
  font-size: 8px;
  font-weight: 700;
  line-height: 1;
}
.dsh-core-ui-thread-mark[data-tone="1"] {
  --workspace-color: #26aa94;
}
.dsh-core-ui-thread-mark[data-tone="2"] {
  --workspace-color: #508bd9;
}
.dsh-core-ui-thread-mark[data-tone="3"] {
  --workspace-color: #b78246;
}
.dsh-core-ui-thread-title {
  font-weight: 500;
  line-height: 1.45;
}
.dsh-core-ui-thread-card[data-active="true"] .dsh-core-ui-thread-title {
  font-weight: 600;
}
.dsh-core-ui-thread-text {
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}
.dsh-core-ui-thread-meta .dsh-core-ui-thread-text,
.dsh-core-ui-thread-detail .dsh-core-ui-thread-text {
  flex: 1 1 auto;
}
.dsh-core-ui-thread-detail > svg {
  flex: none;
}

.dsh-core-ui-thread-status {
  display: inline-flex;
  align-items: center;
  gap: 4px;
  font-weight: 500;
  white-space: nowrap;
}
.dsh-core-ui-thread-status::before {
  content: "";
  width: 6px;
  height: 6px;
  border-radius: 50%;
  background: currentColor;
}
.dsh-core-ui-thread-status[data-tone="warning"] {
  color: color-mix(in srgb, #df9a3d 72%, var(--dsw-alias-label-primary, CanvasText));
}
.dsh-core-ui-thread-status[data-tone="running"] {
  color: color-mix(in srgb, #6d96dc 72%, var(--dsw-alias-label-primary, CanvasText));
}
.dsh-core-ui-thread-status[data-tone="finished"] {
  color: color-mix(in srgb, #31ac88 72%, var(--dsw-alias-label-primary, CanvasText));
}
.dsh-core-ui-group-with-action {
  position: relative;
}
.dsh-core-ui-group-action {
  position: absolute;
  inset-block-start: 4px;
  inset-inline-end: 4px;
}
`;window.__ModuleLoader__.load({id:"@local/amirreza-ui-core",factory(e){let l=u(e("react"));return{apply(d){d.effect(()=>{let n=document.createElement("style");return n.dataset.dshCoreUi="",n.textContent=c,document.head.append(n),()=>n.remove()},"core ui: component styles"),d.reflect.provide("coreUi",l)}}}});})();
