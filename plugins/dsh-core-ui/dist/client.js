(()=>{function p(o){function s({className:r="",type:t="button",variant:e="ghost",size:n="icon-sm",...u}){return o.createElement("button",{...u,type:t,"data-slot":"button","data-variant":e,"data-size":n,className:`dsh-core-ui-button ${r}`})}function d({className:r="",type:t="text",...e}){return o.createElement("input",{...e,type:t,"data-slot":"input",className:`dsh-core-ui-input ${r}`})}function a({className:r="",initialFocusRef:t,onDismiss:e,...n}){let u=o.useRef(null);return o.useLayoutEffect(()=>{let i=u.current;return i?.showModal(),t?.current?.focus(),()=>{i?.close()}},[t]),o.createElement("dialog",{...n,ref:u,role:"dialog","aria-modal":"true",className:`dsh-core-ui-dialog ${r}`,"data-dsh-animate-in":"dialog",onCancel:i=>{i.preventDefault(),e()},onClick:i=>{i.target===i.currentTarget&&e()}})}function c({trigger:r,children:t}){let e=o.useId();return o.createElement(o.Fragment,null,o.createElement(s,{popoverTarget:e,variant:"secondary",size:"xs"},r),o.createElement("div",{id:e,popover:"auto",className:"dsh-core-ui-popover","data-dsh-animate-in":"popover"},t))}function b({className:r="",type:t="button",isActive:e=!1,...n}){return o.createElement("button",{...n,type:t,"data-slot":"sidebar-menu-button","data-active":e,className:`dsh-core-ui-sidebar-menu-button ${r}`})}function m({label:r,children:t,...e}){return o.createElement("details",{...e,"data-slot":"sidebar-group","data-dsh-animate-in":"disclosure"},o.createElement("summary",null,r),o.createElement("div",{"data-dsh-disclosure-content":""},t))}return{Button:s,Input:d,Dialog:a,Popover:c,SidebarMenuButton:b,SidebarGroup:m}}var l=`.dsh-core-ui-button {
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
`;window.__ModuleLoader__.load({id:"@local/dsh-core-ui",factory(o){let s=p(o("react"));return{apply(d){d.effect(()=>{let a=document.createElement("style");return a.dataset.dshCoreUi="",a.textContent=l,document.head.append(a),()=>a.remove()},"core ui: component styles"),d.reflect.provide("coreUi",s)}}}});})();
