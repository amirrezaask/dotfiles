(()=>{function c(o){function a({className:t="",type:r="button",variant:e="ghost",size:p="icon-sm",...d}){return o.createElement("button",{...d,type:r,"data-slot":"button","data-variant":e,"data-size":p,className:`dsh-core-ui-button ${t}`})}function s({className:t="",type:r="text",...e}){return o.createElement("input",{...e,type:r,"data-slot":"input",className:`dsh-core-ui-input ${t}`})}function n({className:t="",initialFocusRef:r,onDismiss:e,...p}){let d=o.useRef(null);return o.useLayoutEffect(()=>{let i=d.current;return i?.showModal(),r?.current?.focus(),()=>{i?.close()}},[r]),o.createElement("dialog",{...p,ref:d,role:"dialog","aria-modal":"true",className:`dsh-core-ui-dialog ${t}`,"data-dsh-animate-in":"dialog",onCancel:i=>{i.preventDefault(),e()},onClick:i=>{i.target===i.currentTarget&&e()}})}function u({trigger:t,children:r}){let e=o.useId();return o.createElement(o.Fragment,null,o.createElement(a,{popoverTarget:e,variant:"secondary",size:"xs"},t),o.createElement("div",{id:e,popover:"auto",className:"dsh-core-ui-popover","data-dsh-animate-in":"popover"},r))}return{Button:a,Input:s,Dialog:n,Popover:u}}var l=`.dsh-core-ui-button {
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
`;window.__ModuleLoader__.load({id:"@local/dsh-core-ui",factory(o){let a=c(o("react"));return{apply(s){s.effect(()=>{let n=document.createElement("style");return n.dataset.dshCoreUi="",n.textContent=l,document.head.append(n),()=>n.remove()},"core ui: component styles"),s.reflect.provide("coreUi",a)}}}});})();
