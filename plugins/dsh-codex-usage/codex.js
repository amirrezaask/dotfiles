import { spawn } from 'node:child_process';
import { homedir } from 'node:os';
import { join } from 'node:path';

function candidates() {
  return [
    ...(process.env.PATH ?? '').split(':').filter(dir => dir.startsWith('/')).map(dir => join(dir, 'codex')),
    '/opt/homebrew/bin/codex', '/usr/local/bin/codex', join(homedir(), '.local/bin/codex'),
    ...['/Applications', join(homedir(), 'Applications')].flatMap(dir => [
      join(dir, 'Codex.app/Contents/Resources/codex'),
      join(dir, 'ChatGPT.app/Contents/Resources/codex-cli/bin/codex'),
    ]),
  ];
}

function windowOf(value) {
  if (!value || !Number.isFinite(value.usedPercent) || !Number.isFinite(value.windowDurationMins) || value.windowDurationMins <= 0) return null;
  return {
    remaining: Math.max(0, Math.min(100, 100 - value.usedPercent)),
    minutes: value.windowDurationMins,
    resetsAt: Number.isFinite(value.resetsAt) && value.resetsAt > 0 ? value.resetsAt : null,
  };
}

export function usageWindows(result) {
  const limits = result?.rateLimitsByLimitId?.codex ?? result?.rateLimits;
  return [windowOf(limits?.primary), windowOf(limits?.secondary)].filter(Boolean).sort((a, b) => a.minutes - b.minutes);
}

function query(executable, signal) {
  return new Promise(resolve => {
    if (signal?.aborted) return resolve({ status: 'unavailable' });
    const child = spawn(executable, ['app-server', '--listen', 'stdio://'], {
      cwd: homedir(), stdio: ['pipe', 'pipe', 'ignore'],
      // Use Codex's own saved login, not keys exported into Harness's environment.
      env: Object.fromEntries(Object.entries(process.env).filter(([key]) => !/^(OPENAI_API_KEY|CODEX_API_KEY|CODEX_ACCESS_TOKEN)$/.test(key))),
    });
    let done = false;
    let buffered = '';
    child.stdout.setEncoding('utf8');
    const timer = setTimeout(() => finish({ status: 'unavailable' }), 12_000);
    const abort = () => finish({ status: 'unavailable' });
    function finish(value) {
      if (done) return;
      done = true;
      clearTimeout(timer);
      signal?.removeEventListener('abort', abort);
      child.stdin.destroy();
      child.stdout.destroy();
      child.kill('SIGKILL');
      resolve(value);
    }
    function send(message) {
      if (!done) child.stdin.write(JSON.stringify(message) + '\n');
    }
    signal?.addEventListener('abort', abort, { once: true });
    child.on('error', error => finish({ status: ['ENOENT', 'EACCES', 'ENOTDIR'].includes(error.code) ? 'missing' : 'unavailable' }));
    child.stdin.on('error', () => {});
    child.stdout.on('error', () => finish({ status: 'unavailable' }));
    child.on('close', () => finish({ status: 'unavailable' }));
    child.stdout.on('data', chunk => {
      buffered += chunk;
      if (buffered.length > 512 * 1024) return finish({ status: 'unavailable' });
      let end;
      while (!done && (end = buffered.indexOf('\n')) !== -1) {
        const line = buffered.slice(0, end);
        buffered = buffered.slice(end + 1);
        let message;
        try { message = JSON.parse(line); } catch { continue; }
        if (!message || typeof message !== 'object') continue;
        if (message.id === 1) {
          if (message.error) return finish({ status: 'unavailable' });
          send({ method: 'initialized' });
          send({ id: 2, method: 'account/read', params: { refreshToken: false } });
        } else if (message.id === 2) {
          if (message.error || !message.result) return finish({ status: 'unavailable' });
          if (!['chatgpt', 'chatgptAuthTokens'].includes(message.result.account?.type)) return finish({ status: 'login' });
          send({ id: 3, method: 'account/rateLimits/read', params: { excludeResetCreditDetails: true } });
        } else if (message.id === 3) {
          if (message.error) return finish({ status: 'unavailable' });
          const windows = usageWindows(message.result);
          return finish(windows.length ? { status: 'ok', windows, checkedAt: Date.now() } : { status: 'no-limits' });
        }
      }
    });
    send({ id: 1, method: 'initialize', params: { clientInfo: { name: 'dsh-codex-usage', version: '1.0.0' } } });
  });
}

export async function readCodexUsage(signal) {
  for (const executable of new Set(candidates())) {
    const value = await query(executable, signal);
    if (value.status !== 'missing') return value;
  }
  return { status: 'missing' };
}
