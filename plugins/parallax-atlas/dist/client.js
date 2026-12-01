"use strict";(()=>{var f=`.px-atlas {
  --mint: #bde6cf;
  --ivory: #eeeedd;
  --ink: #101915;
  --soft: #a3b6a9;
  --rule: #36453c;
  --orange: #ff7958;
  --mono: ui-monospace, "SFMono-Regular", Consolas, monospace;
  position: fixed;
  inset: 0;
  z-index: 45;
  overflow: auto;
  overscroll-behavior: contain;
  color-scheme: dark;
  background: var(--ink);
  color: var(--ivory);
  font:
    15px/1.45 "Helvetica Neue",
    Arial,
    sans-serif;
  isolation: isolate;
  text-align: left;
}
.px-atlas * {
  box-sizing: border-box;
}
.px-wrap {
  width: min(100%, 1640px);
  padding: 0 clamp(20px, 4vw, 70px);
  margin: auto;
}
.px-atlas button {
  appearance: none;
  cursor: pointer;
  color: inherit;
  background: none;
  border: 0;
  border-radius: 0;
  font: inherit;
  -webkit-app-region: no-drag;
}
.px-atlas button:focus-visible {
  outline: 2px solid var(--orange);
  outline-offset: 3px;
}
.px-atlas button:disabled {
  opacity: 0.45;
  cursor: not-allowed;
}
.px-bar,
.px-list-head,
.px-footer {
  display: flex;
  align-items: center;
  justify-content: space-between;
}
.px-bar {
  height: 64px;
  border-bottom: 1px solid var(--rule);
  -webkit-app-region: drag;
}
.px-brand {
  display: flex;
  align-items: center;
  gap: 12px;
  font-weight: 650;
  font-size: 17px;
}
html[data-platform="darwin"]:not([data-fullscreen]) .px-bar {
  padding-inline-start: max(0px, calc(86px - 4vw));
}
.px-brand svg,
.px-bar b {
  color: var(--mint);
}
.px-brand i {
  font-weight: 300;
  color: #668272;
}
.px-brand small {
  color: var(--soft);
  font-size: 13px;
  font-weight: 400;
}
.px-atlas .px-chat {
  font-size: 13px;
  border: 1px solid var(--rule);
  border-radius: 3px;
  padding: 7px 12px;
}
.px-chat b {
  margin-left: 8px;
}
.px-label,
.px-plate figcaption,
.px-number,
.px-row time {
  font: 10px/1.4 var(--mono);
  letter-spacing: 0.13em;
  text-transform: uppercase;
  color: var(--soft);
}
.px-hero {
  display: grid;
  grid-template-columns: 1.04fr 1fr;
  gap: 3%;
  align-items: center;
  padding: clamp(34px, 4.7vw, 72px) 0;
  border-bottom: 1px solid var(--rule);
}
.px-intro {
  min-width: 0;
}
.px-kicker,
.px-section-label,
.px-plate figcaption {
  display: flex;
  align-items: center;
  gap: 10px;
}
.px-kicker:before {
  content: "";
  width: 8px;
  height: 8px;
  background: var(--orange);
}
.px-kicker i {
  height: 1px;
  width: 25px;
  background: #738779;
}
.px-atlas h1 {
  font:
    900 clamp(54px, 8.65vw, 142px)/0.87 "Helvetica Neue",
    Arial,
    sans-serif;
  letter-spacing: -0.08em;
  color: var(--mint);
  margin: 24px 0 12px -0.055em;
}
.px-deck {
  font:
    italic clamp(24px, 2.9vw, 46px)/1.15 Georgia,
    "Times New Roman",
    serif;
  letter-spacing: -0.04em;
  margin: 0;
}
.px-description {
  font-size: clamp(13px, 1.08vw, 17px);
  color: var(--soft);
  margin: 16px 0 24px;
  max-width: 38ch;
}
.px-actions {
  display: flex;
  align-items: center;
  gap: 18px;
}
.px-atlas .px-launch {
  display: inline-flex;
  align-items: center;
  gap: 12px;
  background: var(--mint);
  color: var(--ink);
  font-weight: 650;
  padding: 10px 17px;
  border-radius: 3px;
}
.px-launch span {
  font-size: 19px;
  line-height: 1;
}
.px-atlas .px-launch:hover {
  background: #d9f1df;
}
.px-atlas .px-resume {
  font-size: 13px;
  padding: 8px 0;
}
.px-resume span {
  color: var(--mint);
  margin-left: 5px;
}
.px-atlas .px-resume:hover,
.px-atlas .px-more:hover,
.px-atlas .px-chat:hover {
  color: var(--mint);
  text-decoration: underline;
}
.px-plate {
  min-width: 0;
  margin: 0;
  background: radial-gradient(ellipse at 50% 45%, #1d3025, transparent 71%);
}
.px-plate img {
  width: 100%;
  height: auto;
  display: block;
}
.px-plate figcaption {
  border-top: 1px solid var(--rule);
  padding: 10px 4px 0;
  letter-spacing: 0.08em;
  font-size: 9px;
}
.px-plate figcaption span:first-child {
  color: var(--orange);
}
.px-plate figcaption i {
  flex: 1;
}
.px-lower {
  display: grid;
  grid-template-columns: minmax(0, 1.8fr) minmax(0, 1fr);
  gap: clamp(26px, 4vw, 64px);
  padding: 32px 0 38px;
}
.px-lower:has(parallax-signal-log:not(:defined)) {
  grid-template-columns: 1fr;
}
.px-lower parallax-signal-log:not(:defined) {
  display: none;
}
.px-section-label i {
  width: 6px;
  height: 6px;
  border: 1px solid var(--mint);
}
.px-list-head {
  padding: 9px 0 17px;
  border-bottom: 1px solid #718276;
  align-items: baseline;
}
.px-list-head h2 {
  font:
    normal clamp(27px, 2.45vw, 40px)/1.12 Georgia,
    serif;
  letter-spacing: -0.045em;
  margin: 0;
}
.px-rows {
  list-style: none;
  padding: 0;
  margin: 0;
}
.px-atlas .px-row {
  display: flex;
  width: 100%;
  align-items: center;
  text-align: left;
  gap: 18px;
  padding: 14px 2px;
  border-bottom: 1px solid var(--rule);
}
.px-row:hover {
  background: #18271f;
}
.px-number {
  color: var(--mint);
}
.px-record {
  min-width: 0;
  flex: 1;
}
.px-record strong,
.px-record small {
  display: block;
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}
.px-record strong {
  font-size: 15px;
  font-weight: 500;
}
.px-record small,
.px-empty {
  font-size: 12px;
  color: var(--soft);
}
.px-record small {
  margin-top: 3px;
}
.px-arrow {
  color: var(--mint);
  font-size: 19px;
}
.px-atlas .px-more {
  font: 12px var(--mono);
  padding: 14px 0;
  color: var(--mint);
}
.px-footer {
  border-top: 1px solid var(--rule);
  padding: 14px 0 22px;
  font-size: 9px;
}
.px-empty {
  padding: 20px 0;
}
.px-atlas::selection,
.px-atlas *::selection {
  background: var(--mint);
  color: var(--ink);
}
@media (max-width: 750px) {
  .px-hero {
    grid-template-columns: 1fr;
    padding: 32px 0 24px;
    gap: 26px;
  }
  .px-atlas h1 {
    font-size: clamp(52px, 16vw, 118px);
    margin-top: 17px;
  }
  .px-plate {
    width: min(100%, 520px);
    justify-self: center;
  }
  .px-lower {
    grid-template-columns: 1fr;
  }
  .px-description {
    max-width: none;
  }
  .px-bar {
    height: 56px;
  }
  .px-wrap {
    padding: 0 20px;
  }
  .px-row time {
    font-size: 9px;
  }
  .px-brand {
    gap: 7px;
  }
  .px-atlas .px-row {
    gap: 10px;
  }
}
`;var M='data:image/svg+xml,<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 600 365" fill="none">%0A<defs><pattern id="grid" width="30" height="30" patternUnits="userSpaceOnUse"><path d="M0 30V0h30" stroke="%23517365" stroke-width=".5"/></pattern><pattern id="dots" width="3.2" height="3.2" patternUnits="userSpaceOnUse"><circle r=".65" fill="%23142a23"/></pattern><radialGradient id="sphere" cx="32%" cy="24%" r="78%"><stop stop-color="%23e4f2dc"/><stop offset=".48" stop-color="%239bcab1"/><stop offset=".82" stop-color="%23496e5e"/><stop offset="1" stop-color="%23162a22"/></radialGradient></defs>%0A<rect width="600" height="365" fill="url(%23grid)" opacity=".55"/><path d="M0.2 47.4h1.3 M532.4 283.9h1.5 M500.8 173.6h1.4 M271.8 349.2h1.0 M244.6 127.1h0.7 M395.0 63.8h1.1 M571.9 221.5h1.1 M470.5 354.1h1.1 M0.3 200.8h1.5 M301.7 81.8h1.2 M301.5 264.9h1.0 M510.7 258.1h1.9 M403.7 182.5h1.6 M148.9 231.6h1.1 M110.3 139.0h1.3 M500.8 231.3h1.4 M381.4 7.3h2.0 M378.9 99.7h1.8 M6.8 180.2h2.2 M5.2 167.6h1.2 M168.9 246.9h0.8 M265.4 174.9h1.0 M227.8 196.6h2.1 M525.7 192.6h2.2 M483.7 233.2h1.7 M68.0 254.8h2.1 M419.4 13.9h1.1 M533.5 225.9h2.0 M517.0 201.6h1.7 M174.6 357.3h1.6 M56.8 345.5h1.7 M10.6 19.5h2.2 M42.7 298.9h1.4 M120.2 348.5h1.0 M120.8 348.5h2.2 M176.7 107.2h1.1 M506.1 160.9h1.0 M110.0 229.5h1.8 M221.5 306.4h1.0 M178.4 318.9h0.7 M329.2 258.8h0.8 M94.5 17.6h1.7 M346.8 130.1h0.7 M230.4 216.3h1.3 M517.8 209.0h0.7 M72.8 178.8h1.8 M540.2 356.8h0.6 M156.6 251.7h1.8 M209.3 343.8h1.4 M18.6 304.0h0.7 M58.3 176.2h2.1 M474.3 164.5h1.5 M565.1 145.6h1.0 M191.9 243.0h1.5 M110.0 338.3h0.8 M99.2 231.2h1.5 M571.2 0.8h0.8 M324.2 217.1h1.1 M462.9 90.6h2.0 M161.6 198.2h1.8 M378.9 233.5h1.5 M201.2 151.2h1.2 M302.5 163.5h1.8 M344.1 138.4h1.8 M249.2 323.0h1.4 M16.5 37.7h1.7 M80.3 59.6h2.0 M231.6 182.0h1.0 M119.7 103.4h2.1 M37.8 12.4h0.8 M295.2 67.9h0.9 M276.1 329.0h2.1 M136.9 202.5h2.1 M446.8 202.7h1.4 M41.8 198.0h1.9 M41.3 14.4h1.6 M469.6 273.3h1.8 M426.4 78.1h1.3 M338.1 213.6h1.2 M236.9 114.5h0.7 M227.2 54.5h1.0 M275.6 88.0h1.0 M579.3 361.6h1.5 M22.6 8.5h0.7" stroke="%23d7e8d8" stroke-linecap="round" opacity=".74"/>%0A<g stroke="%23729688" stroke-width=".7"><path d="M0 183h600M300 10v338" stroke-dasharray="3 5"/><circle cx="300" cy="183" r="139" stroke-dasharray="1 4"/><g transform="translate(300 183)"><path d="M0 -139v8" transform="rotate(0)"/><path d="M0 -139v3" transform="rotate(5)"/><path d="M0 -139v3" transform="rotate(10)"/><path d="M0 -139v3" transform="rotate(15)"/><path d="M0 -139v3" transform="rotate(20)"/><path d="M0 -139v3" transform="rotate(25)"/><path d="M0 -139v8" transform="rotate(30)"/><path d="M0 -139v3" transform="rotate(35)"/><path d="M0 -139v3" transform="rotate(40)"/><path d="M0 -139v3" transform="rotate(45)"/><path d="M0 -139v3" transform="rotate(50)"/><path d="M0 -139v3" transform="rotate(55)"/><path d="M0 -139v8" transform="rotate(60)"/><path d="M0 -139v3" transform="rotate(65)"/><path d="M0 -139v3" transform="rotate(70)"/><path d="M0 -139v3" transform="rotate(75)"/><path d="M0 -139v3" transform="rotate(80)"/><path d="M0 -139v3" transform="rotate(85)"/><path d="M0 -139v8" transform="rotate(90)"/><path d="M0 -139v3" transform="rotate(95)"/><path d="M0 -139v3" transform="rotate(100)"/><path d="M0 -139v3" transform="rotate(105)"/><path d="M0 -139v3" transform="rotate(110)"/><path d="M0 -139v3" transform="rotate(115)"/><path d="M0 -139v8" transform="rotate(120)"/><path d="M0 -139v3" transform="rotate(125)"/><path d="M0 -139v3" transform="rotate(130)"/><path d="M0 -139v3" transform="rotate(135)"/><path d="M0 -139v3" transform="rotate(140)"/><path d="M0 -139v3" transform="rotate(145)"/><path d="M0 -139v8" transform="rotate(150)"/><path d="M0 -139v3" transform="rotate(155)"/><path d="M0 -139v3" transform="rotate(160)"/><path d="M0 -139v3" transform="rotate(165)"/><path d="M0 -139v3" transform="rotate(170)"/><path d="M0 -139v3" transform="rotate(175)"/><path d="M0 -139v8" transform="rotate(180)"/><path d="M0 -139v3" transform="rotate(185)"/><path d="M0 -139v3" transform="rotate(190)"/><path d="M0 -139v3" transform="rotate(195)"/><path d="M0 -139v3" transform="rotate(200)"/><path d="M0 -139v3" transform="rotate(205)"/><path d="M0 -139v8" transform="rotate(210)"/><path d="M0 -139v3" transform="rotate(215)"/><path d="M0 -139v3" transform="rotate(220)"/><path d="M0 -139v3" transform="rotate(225)"/><path d="M0 -139v3" transform="rotate(230)"/><path d="M0 -139v3" transform="rotate(235)"/><path d="M0 -139v8" transform="rotate(240)"/><path d="M0 -139v3" transform="rotate(245)"/><path d="M0 -139v3" transform="rotate(250)"/><path d="M0 -139v3" transform="rotate(255)"/><path d="M0 -139v3" transform="rotate(260)"/><path d="M0 -139v3" transform="rotate(265)"/><path d="M0 -139v8" transform="rotate(270)"/><path d="M0 -139v3" transform="rotate(275)"/><path d="M0 -139v3" transform="rotate(280)"/><path d="M0 -139v3" transform="rotate(285)"/><path d="M0 -139v3" transform="rotate(290)"/><path d="M0 -139v3" transform="rotate(295)"/><path d="M0 -139v8" transform="rotate(300)"/><path d="M0 -139v3" transform="rotate(305)"/><path d="M0 -139v3" transform="rotate(310)"/><path d="M0 -139v3" transform="rotate(315)"/><path d="M0 -139v3" transform="rotate(320)"/><path d="M0 -139v3" transform="rotate(325)"/><path d="M0 -139v8" transform="rotate(330)"/><path d="M0 -139v3" transform="rotate(335)"/><path d="M0 -139v3" transform="rotate(340)"/><path d="M0 -139v3" transform="rotate(345)"/><path d="M0 -139v3" transform="rotate(350)"/><path d="M0 -139v3" transform="rotate(355)"/></g><path d="M77 274 484 74M220 347 390 20" stroke-dasharray="7 4 1 4"/></g>%0A<g transform="translate(300 183)"><g stroke="%2390b8a2"><ellipse rx="228" ry="70" transform="rotate(-20)"/><ellipse rx="196" ry="84" transform="rotate(24)" stroke-dasharray="3 3"/><ellipse rx="125" ry="112" transform="rotate(-57)" opacity=".35"/></g>%0A<g transform="rotate(-19)"><circle r="82" fill="url(%23sphere)" stroke="%23bad9bd"/><circle r="82" fill="url(%23dots)"/><path d="M-9.2 -81.5q9.2 3.9 18.4 0 M-18.2 -79.9q18.2 7.7 36.5 0 M-27.1 -77.4q27.1 11.4 54.2 0 M-35.6 -73.9q35.6 14.9 71.2 0 M-43.6 -69.4q43.6 18.3 87.3 0 M-51.1 -64.1q51.1 21.5 102.3 0 M-58.0 -58.0q58.0 24.4 116.0 0 M-64.1 -51.1q64.1 26.9 128.2 0 M-69.4 -43.6q69.4 29.2 138.9 0 M-73.9 -35.6q73.9 31.0 147.8 0 M-77.4 -27.1q77.4 32.5 154.8 0 M-79.9 -18.2q79.9 33.6 159.9 0 M-81.5 -9.2q81.5 34.2 163.0 0 M-82.0 0.0q82.0 34.4 164.0 0 M-81.5 9.2q81.5 34.2 163.0 0 M-79.9 18.2q79.9 33.6 159.9 0 M-77.4 27.1q77.4 32.5 154.8 0 M-73.9 35.6q73.9 31.0 147.8 0 M-69.4 43.6q69.4 29.2 138.9 0 M-64.1 51.1q64.1 26.9 128.2 0 M-58.0 58.0q58.0 24.4 116.0 0 M-51.1 64.1q51.1 21.5 102.3 0 M-43.6 69.4q43.6 18.3 87.3 0 M-35.6 73.9q35.6 14.9 71.2 0 M-27.1 77.4q27.1 11.4 54.2 0 M-18.2 79.9q18.2 7.7 36.5 0 M-9.2 81.5q9.2 3.9 18.4 0" stroke="%2317372a" stroke-width="1.3" opacity=".68"/><path d="M0 -82Q-156 -73 -78 0Q-68.64 66 0 82 M0 -82Q-136 -73 -68 0Q-59.84 66 0 82 M0 -82Q-106 -73 -53 0Q-46.64 66 0 82 M0 -82Q-62 -73 -31 0Q-27.28 66 0 82 M0 -82Q0 -73 0 0Q0 66 0 82 M0 -82Q62 -73 31 0Q27.28 66 0 82 M0 -82Q106 -73 53 0Q46.64 66 0 82 M0 -82Q136 -73 68 0Q59.84 66 0 82 M0 -82Q156 -73 78 0Q68.64 66 0 82" stroke="%23284b3c" stroke-width=".6"/></g>%0A<g transform="rotate(-20)" stroke="%23bddcc5"><path d="M-228 0a228 70 0 0 0 456 0"/><path d="M-213 0a213 58 0 0 0 426 0" opacity=".55"/><circle cx="-176" cy="44" r="5" fill="%23e5edd8"/></g>%0A<g transform="rotate(24)"><path d="M-196 0a196 84 0 0 0 392 0" stroke="%23b6c4a8" stroke-dasharray="3 3"/></g></g>%0A<g stroke="%23ff795a"><circle cx="471" cy="81" r="9"/><circle cx="471" cy="81" r="3" fill="%23ff795a"/><path d="m481 77 17-17h39M109 279l-18 17H57"/></g>%0A<g fill="%23a4bcad" font-family="monospace" font-size="8" letter-spacing="1.2"><text x="498" y="54">NODE 02</text><text x="33" y="310">ECLIPTIC</text><text x="16" y="21">PL. 001</text><text x="496" y="346">EQ / J2000</text></g>%0A<g stroke="%239fb9a6"><path d="M9 33V9h24m534 0h24v24M9 332v24h24m534 0h24v-24" stroke-width="1.2"/><path d="M95 64v10m-5-5h10M516 237v12m-6-6h12M182 310v8m-4-4h8"/></g></svg>%0A';window.__ModuleLoader__.load({id:"@local/parallax-atlas",factory(h){let t=h("react"),{createPortal:g}=h("react-dom");function x(){return t.createElement("svg",{viewBox:"0 0 32 32","aria-hidden":"true",width:"27",height:"27",fill:"none",stroke:"currentColor"},t.createElement("circle",{cx:"16",cy:"16",r:"8"}),t.createElement("ellipse",{cx:"16",cy:"16",rx:"15",ry:"5",transform:"rotate(-35 16 16)"}),t.createElement("circle",{cx:"16",cy:"16",r:"2",fill:"currentColor"}))}return{inject:["slots","layout","uiWorkspace"],apply(r){let n="parallax-atlas",p=()=>r.layout.selectPanel(null);function v({useSessions:i,useWorkspaces:b,useRemoteAccess:y}){let l=i(a=>a),d=b(a=>a),w=y("session/create"),[m,k]=t.useState(5),N=new Set(d.archivedSessionIds),S=new Map(d.items.flatMap(a=>a.sessionIds.map(o=>[o,a.title]))),e=l.ids.map(a=>l.byId[a]).filter(a=>!!a&&!N.has(a.id)&&a.origin!=="subagent"&&(!a.blank||!!a.retainedBy.mainView)).sort((a,o)=>o.updatedAt-a.updatedAt),s=l.phase==="ready"&&d.phase==="ready",c=a=>{p(),r.uiWorkspace.openSession(a)};return g(t.createElement("main",{className:"px-atlas","aria-label":"Parallax observatory"},t.createElement("style",null,f),t.createElement("div",{className:"px-wrap"},t.createElement("header",{className:"px-bar","data-window-drag":""},t.createElement("span",{className:"px-brand"},t.createElement(x,null)," Parallax ",t.createElement("i",null,"/")," ",t.createElement("small",null,"Observatory")),t.createElement("button",{className:"px-chat",onClick:p},"Native chat ",t.createElement("b",null,"\u2197"))),t.createElement("section",{className:"px-hero"},t.createElement("div",{className:"px-intro"},t.createElement("span",{className:"px-label px-kicker"},"Field atlas ",t.createElement("i",null)," Series 01"),t.createElement("h1",null,"PARALLAX"),t.createElement("p",{className:"px-deck"},"Session observatory"),t.createElement("p",{className:"px-description"},"Launch a new conversation or return to a session in orbit."),t.createElement("div",{className:"px-actions"},t.createElement("button",{className:"px-launch",disabled:!w,onClick:()=>{p(),r.uiWorkspace.startSession()}},t.createElement("span",null,"\uFF0B")," New session"),s&&e[0]&&t.createElement("button",{className:"px-resume",onClick:()=>c(e[0].id)},"Resume latest ",t.createElement("span",null,"\u2197")))),t.createElement("figure",{className:"px-plate"},t.createElement("img",{src:M,alt:"Engraved mint celestial sphere with intersecting orbital paths and a marked tracking node"}),t.createElement("figcaption",null,t.createElement("span",null,"Fig. 01")," Orbital projection ",t.createElement("i",null)," ",t.createElement("span",null,"Survey plate")))),t.createElement("div",{className:"px-lower"},t.createElement("section",{"aria-labelledby":"px-index"},t.createElement("div",{className:"px-label px-section-label"},t.createElement("i",null)," 01 / Directory"),t.createElement("div",{className:"px-list-head"},t.createElement("h2",{id:"px-index"},"Session index"),t.createElement("span",{className:"px-label"},s?String(e.length).padStart(2,"0"):"\u2014"," records")),s?e.length===0?t.createElement("p",{className:"px-empty"},"No sessions in orbit. Start a new session to begin."):t.createElement("ol",{className:"px-rows"},e.slice(0,m).map((a,o)=>t.createElement("li",{key:a.id},t.createElement("button",{className:"px-row",onClick:()=>c(a.id)},t.createElement("span",{className:"px-number"},String(o+1).padStart(2,"0")),t.createElement("span",{className:"px-record"},t.createElement("strong",null,a.displayTitle||"Untitled session"),t.createElement("small",null,S.get(a.id)||a.cwd?.split(/[/\\]/).filter(Boolean).at(-1)||"Session")),t.createElement("time",{dateTime:new Date(a.updatedAt).toISOString()},new Date(a.updatedAt).toLocaleDateString(void 0,{month:"short",day:"numeric"})),t.createElement("span",{className:"px-arrow"},"\u2197"))))):t.createElement("p",{role:"status",className:"px-empty"},"Loading sessions\u2026"),s&&e.length>m&&t.createElement("button",{className:"px-more",onClick:()=>k(a=>a+20)},"Show more sessions \u2193")),t.createElement("parallax-signal-log")),t.createElement("footer",{className:"px-footer px-label"},t.createElement("span",null,"PX\u201401 / Parallax"),t.createElement("span",null,"Session observatory")))),document.body)}function u(){return t.createElement("button",{title:"Return to Parallax observatory","aria-label":"Return to Parallax observatory",style:{display:"inline-flex",alignItems:"center",gap:5,padding:"3px 8px",border:"1px solid currentColor",borderRadius:3,color:"inherit",background:"transparent",cursor:"pointer",fontSize:12},onClick:()=>r.layout.selectPanel(n)},t.createElement(x,null)," Parallax")}r.slots.inject("conversation.header.leading",()=>r.slots.register({name:"conversation.header.leading"},u)),r.slots.inject("main",()=>{let i=r.slots.register({name:"main",key:n},v);return r.layout.selectPanel(n),i})}}}});})();
