window.__ModuleLoader__.load({
  id: '@local/dsh-codex-usage',
  factory(require) {
    const React = require('react');
    const h = React.createElement;
    const ns = 'local.codex-usage';
    const colors = {
      text: 'var(--dsw-alias-text-secondary)',
    };
    const en = {
      name: 'Codex', title: 'Codex subscription usage', loading: 'Checking usage…',
      login: 'Sign in to Codex with ChatGPT, then wait for the next check', missing: 'Install the Codex CLI to see usage',
      unavailable: 'Usage unavailable; retrying automatically', 'no-limits': 'No usage windows reported', stale: 'Last checked {time}; refresh failed',
      remaining: '{window}: {percent} left', reset: 'Resets {time}',
    };
    const zh = {
      name: 'Codex', title: 'Codex 订阅用量', loading: '正在查询用量…',
      login: '请在 Codex 中使用 ChatGPT 登录', missing: '未找到 Codex CLI',
      unavailable: '暂时无法获取用量，将自动重试', 'no-limits': '未返回用量周期', stale: '上次查询：{time}；刷新失败',
      remaining: '{window}：剩余 {percent}', reset: '{time} 重置',
    };
    const interpolate = (text, values) => text.replace(/\{(\w+)\}/g, (_, key) => values[key] ?? '');
    const row = {
      display: 'flex', alignItems: 'baseline', flexWrap: 'wrap', columnGap: 9, rowGap: 2,
      minWidth: 0, color: colors.text, fontSize: 11, lineHeight: '16px', fontVariantNumeric: 'tabular-nums',
    };
    const quotaButton = {
      appearance: 'none', font: 'inherit', color: 'inherit', cursor: 'pointer',
      background: 'var(--dsw-alias-interactive-bg-hover)', border: 0, borderRadius: 'var(--dsw-radius-sm)',
      padding: '2px 6px', minHeight: 24, pointerEvents: 'auto',
    };
    const resetPopover = {
      position: 'fixed', positionAnchor: 'auto', top: 12, right: 12,
      bottom: 'max(12px, calc(anchor(top, 24px) + 6px))',
      left: 'max(12px, min(anchor(left, 12px), calc(100% - 252px)))',
      alignSelf: 'end', justifySelf: 'start', width: 'max-content', maxWidth: 'min(240px, calc(100% - 24px))',
      boxSizing: 'border-box', margin: 0, padding: '6px 10px',
      border: '1px solid var(--dsw-alias-border-l1)', borderRadius: 'var(--dsw-radius-lg)',
      background: 'var(--dsw-specific-menu)', backdropFilter: 'var(--dsw-menu-backdrop-filter)',
      boxShadow: 'var(--dsw-elevation-prominent)', color: 'var(--dsw-alias-label-secondary)',
      fontSize: 12, lineHeight: '20px', pointerEvents: 'auto',
    };
    return {
      inject: ['slots', 'locale', 'modelDirectories'],
      apply(ctx) {
        let value = { status: 'loading' };
        const listeners = new Set();
        let onVisible = () => {};
        const subscribe = listener => {
          listeners.add(listener);
          if (listeners.size === 1) onVisible();
          return () => listeners.delete(listener);
        };
        ctx.effect(() => ctx.locale.register(ns, { en, zh }), 'Codex usage labels');
        ctx.effect(() => {
          const lifetime = new AbortController();
          let timer;
          let pending = false;
          let lastPoll = 0;
          function schedule() {
            if (lifetime.signal.aborted || pending || !listeners.size) return;
            clearTimeout(timer);
            timer = setTimeout(refresh, Math.max(0, 60_000 - (Date.now() - lastPoll)));
          }
          async function refresh() {
            if (lifetime.signal.aborted || pending || !listeners.size) return;
            pending = true;
            let next;
            try {
              const carrier = window.__DSH_TRANSPORT__;
              const send = carrier?.fetch ? carrier.fetch.bind(carrier) : window.fetch.bind(window);
              const response = await send('api/local.codex-usage', { signal: AbortSignal.any([lifetime.signal, AbortSignal.timeout(15_000)]) });
              next = response.ok ? await response.json() : { status: 'unavailable' };
            } catch { next = { status: 'unavailable' }; }
            if (lifetime.signal.aborted) return;
            value = next.status === 'unavailable' && value.status === 'ok' ? { ...value, stale: true } : next;
            lastPoll = Date.now();
            pending = false;
            for (const listener of listeners) listener();
            schedule();
          }
          onVisible = schedule;
          schedule();
          return () => { onVisible = () => {}; lifetime.abort(); clearTimeout(timer); };
        }, 'Codex usage polling');
        function Badge({ t }) {
          const snapshot = React.useSyncExternalStore(subscribe, () => value);
          const badgeId = React.useId();
          const lang = document.documentElement.lang || undefined;
          const units = (number, unit) => new Intl.NumberFormat(lang, { style: 'unit', unit, unitDisplay: 'narrow' }).format(number);
          function label(minutes) {
            if (minutes % 1440 === 0) return units(minutes / 1440, 'day');
            if (minutes % 60 === 0) return units(minutes / 60, 'hour');
            return units(minutes, 'minute');
          }
          const pieces = snapshot.status === 'ok' ? snapshot.windows.map((item, i) => {
            const remaining = interpolate(t('remaining'), {
              window: label(item.minutes),
              percent: new Intl.NumberFormat(lang, { style: 'percent', maximumFractionDigits: 1 }).format(item.remaining / 100),
            });
            const reset = item.resetsAt ? interpolate(t('reset'), {
              time: new Intl.DateTimeFormat(lang, { weekday: 'short', hour: 'numeric', minute: '2-digit', timeZoneName: 'short' }).format(item.resetsAt * 1000),
            }) : '';
            if (!reset) return h('span', { key: i }, remaining);
            const popoverId = `codex-reset-${badgeId}-${i}`;
            return h(React.Fragment, { key: i },
              h('button', { type: 'button', popovertarget: popoverId, style: quotaButton }, remaining,
                h('span', { 'aria-hidden': true, style: { marginInlineStart: 4 } }, '▾')),
              h('div', { id: popoverId, popover: 'auto', 'data-dsh-animate-in': 'popover', style: resetPopover }, reset));
          }) : [h('span', { key: 'status' }, t(snapshot.status))];
          if (snapshot.stale) {
            pieces.push(h('span', { key: 'stale' }, interpolate(t('stale'), {
              time: new Intl.DateTimeFormat(lang, { dateStyle: 'short', timeStyle: 'short' }).format(snapshot.checkedAt),
            })));
          }
          return h('div', {
            role: 'group', 'aria-label': t('title'),
            style: row,
          }, h('strong', { style: { fontWeight: 600 } }, t('name')), ...pieces);
        }
        const emptySubscribe = () => () => {};
        function UsageForSession({ sessionId, ...props }) {
          const store = React.useMemo(() => {
            if (!sessionId) return undefined;
            try { return ctx.modelDirectories.directoryFor(sessionId).store; } catch { return undefined; }
          }, [sessionId]);
          const listen = React.useCallback(listener => store ? store.subscribe(listener) : emptySubscribe(), [store]);
          const read = React.useCallback(() => {
            const model = store?.getSnapshot();
            return model?.routable === true && model.current?.provider === 'openai-codex';
          }, [store]);
          return React.useSyncExternalStore(listen, read) ? h(Badge, props) : null;
        }
        ctx.slots.inject('conversation.composer.dock', () => ctx.slots.register({
          name: 'conversation.composer.dock', id: 'local-codex-usage', order: 5, locale: ns,
        }, UsageForSession));
      },
    };
  },
});
