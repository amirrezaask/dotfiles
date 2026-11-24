import { readFileSync } from 'node:fs';

export const inject = ['systemPrompt'];

const PROMPT = readFileSync(new URL('./prompt.md', import.meta.url), 'utf8').trim();
const REPLACED = new Set(['harness:identity', 'deployment:persona-prefix']);

/**
 * Whether this step should receive the Codex-style prompt.
 * @param {string | undefined} provider
 * @param {string | undefined} model
 * @returns {boolean}
 */
export function isGptTarget(provider, model) {
  if (provider === 'openai-codex') return true;
  return typeof model === 'string' && /(^|[/:])gpt-/i.test(model);
}

/**
 * Replace the harness identity and deployment persona with the GPT prompt,
 * leaving tool sections, runtime context, and policy sections intact.
 * @param {readonly { name: string, text: string, interpolate?: boolean }[]} sections
 * @param {string | undefined} provider
 * @param {string | undefined} model
 * @param {string} prompt
 * @returns {{ name: string, text: string, interpolate?: boolean }[]}
 */
export function rewriteSections(sections, provider, model, prompt) {
  if (!isGptTarget(provider, model)) return [...sections];
  return [
    {
      name: 'codex:persona',
      text: prompt.replaceAll('{{model}}', model ?? 'the selected GPT model'),
      interpolate: false,
    },
    ...sections.filter(section => !REPLACED.has(section.name)),
  ];
}

export function apply(ctx) {
  ctx.on('system-prompt/assemble', (assembly, context, next) => {
    const selection = context.modelSelection;
    const provider = selection?.provider ?? context.agent?.options.provider;
    const model = selection?.model ?? context.agent?.options.model;
    assembly.sections = rewriteSections(assembly.sections, provider, model, PROMPT);
    return next();
  });
}
