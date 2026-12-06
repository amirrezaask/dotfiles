import { writeFile } from 'node:fs/promises'
import { join } from 'node:path'
import { textOfContent } from './tool-format.ts'

function messageText(message: { content?: unknown } | undefined): string {
  return message === undefined ? '' : textOfContent(message.content)
}

/** Write a Markdown transcript of the committed session log to the workspace. */
export async function exportSessionTranscript(
  session: any,
  title: string,
  sessionId: string,
  directory: string = process.cwd(),
): Promise<string> {
  const total = typeof session.seq === 'number' ? session.seq : 0
  const heading = title === '' ? sessionId : title
  const lines: string[] = ['# ' + heading, '']
  for (let index = 0; index < total; index += 1) {
    const event = session.eventAt(index)
    if (event === undefined) break
    if (event.type === 'user/message' && event.data?.source?.kind === 'user') {
      lines.push('## User', '', messageText(event.data), '')
    } else if (event.type === 'assistant/message') {
      const text = messageText(event.data?.message)
      if (text.trim() !== '') lines.push('## Assistant', '', text, '')
    } else if (event.type === 'tool/call') {
      lines.push('### Tool · ' + String(event.data?.name ?? 'tool'), '', '\u0060\u0060\u0060json', String(event.data?.arguments ?? ''), '\u0060\u0060\u0060', '')
    } else if (event.type === 'tool/result') {
      const output = textOfContent(event.data?.message?.content)
      if (output.trim() !== '') {
        const body = output.length > 4000 ? output.slice(0, 4000) + '…' : output
        lines.push('\u0060\u0060\u0060text', body, '\u0060\u0060\u0060', '')
      }
    }
  }
  const safe = String(session.header?.id ?? sessionId).replace(/[^a-zA-Z0-9_.-]/g, '-')
  const target = join(directory, 'dsh-session-' + safe + '.md')
  await writeFile(target, lines.join('\n'), 'utf8')
  return target
}