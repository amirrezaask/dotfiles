import { readCodexUsage } from './codex.js';

export const inject = ['connection'];
const endpoint = '/api/local.codex-usage';
const ttl = {
  ok: 55_000,
  'no-limits': 55_000,
  login: 20_000,
  unavailable: 15_000,
};

export function apply(ctx) {
  ctx.effect(() => {
    const lifetime = new AbortController();
    let pending;
    let cached;
    let expires = 0;
    const dispose = ctx.connection.fetch.register({
      path: endpoint,
      methods: ['GET'],
      requestBody: 'buffered',
      async fetch() {
        if (Date.now() >= expires) {
          pending ??= readCodexUsage(lifetime.signal)
            .catch(() => ({ status: 'unavailable' }))
            .then(value => {
              cached = value;
              expires = Date.now() + (ttl[value.status] ?? ttl.unavailable);
            })
            .finally(() => { pending = undefined; });
          await pending;
        }
        return Response.json(cached ?? { status: 'unavailable' }, {
          headers: { 'cache-control': 'no-store' },
        });
      },
    });
    return () => {
      lifetime.abort();
      return dispose();
    };
  }, 'codex-usage: authenticated snapshot');
}
