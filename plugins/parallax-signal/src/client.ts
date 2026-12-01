import css from './signal.css';
import { changes, type Signal, type Snapshot } from './feed.ts';

type Context = { sessions: { list: { getSnapshot(): Snapshot; subscribe(update: () => void): () => void } }; effect(start: () => () => void, name: string): void };
declare const window: Window & { __ModuleLoader__: { load(plugin: { id: string; factory(): { inject: string[]; apply(ctx: Context): void } }): void } };
const tag = 'parallax-signal-log';
const clock = new Intl.DateTimeFormat(undefined, { hour: '2-digit', minute: '2-digit', hourCycle: 'h23' });

class SignalLog extends HTMLElement {
  static entries: Signal[] = [];
  static listeners = new Set<SignalLog>();
  private root = this.attachShadow({ mode: 'open' });
  private paused = false;
  constructor() {
    super();
    this.root.innerHTML = '<section aria-labelledby="title"><header><small>TELEMETRY</small><span class="mode"></span></header><div class="bar"><h2 id="title">Signal Log</h2><button type="button" aria-label="Pause signal display">Pause</button></div><ol aria-label="Recent Harness activity, newest first" tabindex="0"></ol><footer></footer></section>';
    const style = document.createElement('style'); style.textContent = css; this.root.prepend(style);
    const button = this.root.querySelector('button')!;
    button.onclick = () => {
      this.paused = !this.paused;
      button.setAttribute('aria-label', this.paused ? 'Resume signal display' : 'Pause signal display');
      button.textContent = this.paused ? 'Resume' : 'Pause';
      this.root.querySelector('.mode')!.textContent = this.paused ? 'HOLD' : 'LIVE';
      this.render();
    };
  }
  connectedCallback() { SignalLog.listeners.add(this); this.render(); }
  disconnectedCallback() { SignalLog.listeners.delete(this); }
  render() {
    if (this.paused) return;
    const list = this.root.querySelector('ol')!;
    const entries = SignalLog.entries;
    this.root.querySelector('.mode')!.textContent = entries.length ? 'LIVE' : 'SYNC';
    list.replaceChildren(...entries.map(entry => {
      const li = document.createElement('li');
      const time = document.createElement('time'); const date = new Date(entry.time);
      time.dateTime = date.toISOString(); time.title = date.toLocaleString(); time.textContent = clock.format(date);
      const label = document.createElement('strong'); label.textContent = entry.label;
      const detail = document.createElement('span'); detail.textContent = entry.detail; detail.title = entry.detail;
      li.append(time, label, detail); return li;
    }));
    this.root.querySelector('footer')!.textContent = entries.length ? 'Local time  /  Newest first' : 'Waiting for the Harness session catalog…';
  }
}
window.__ModuleLoader__.load({ id: '@local/parallax-signal', factory: () => ({
  inject: ['sessions'],
  apply(ctx) {
    if (!customElements.get(tag)) customElements.define(tag, SignalLog);
    const view = customElements.get(tag) as typeof SignalLog;
    ctx.effect(() => {
      let previous: Snapshot | undefined;
      const update = () => {
        const next = ctx.sessions.list.getSnapshot();
        if (next.phase !== 'ready') return;
        const fresh = changes(previous, next, Date.now()); previous = next;
        if (!fresh.length) return;
        view.entries = [...fresh, ...view.entries].sort((a,b) => b.time - a.time).slice(0, 24);
        view.listeners.forEach(el => el.render());
      };
      const unsubscribe = ctx.sessions.list.subscribe(update); update();
      return () => { unsubscribe(); view.entries = []; view.listeners.forEach(el => el.render()); };
    }, 'parallax-signal: observe session catalog');
  }
}) });
