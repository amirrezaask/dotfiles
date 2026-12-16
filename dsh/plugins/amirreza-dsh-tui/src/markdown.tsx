import React, { type ReactNode } from 'react'
import { Box, Text } from 'ink'

function inline(text: string, key: string): ReactNode[] {
  const nodes: ReactNode[] = []
  const pattern = /(`[^`]*`|\*\*[^*]+\*\*)/g
  let last = 0
  let match: RegExpExecArray | null
  let index = 0
  while ((match = pattern.exec(text)) !== null) {
    if (match.index > last) nodes.push(text.slice(last, match.index))
    const token = match[0]!
    if (token.startsWith('`')) {
      nodes.push(<Text key={`${key}-${index}`} color="cyan">{token.slice(1, -1)}</Text>)
    } else {
      nodes.push(<Text key={`${key}-${index}`} bold>{token.slice(2, -2)}</Text>)
    }
    last = match.index + token.length
    index += 1
  }
  if (last < text.length) nodes.push(text.slice(last))
  return nodes
}

/**
 * A deliberately small Markdown renderer: fenced code, headings, bullets and
 * inline code. It runs once when an assistant message is committed, never on
 * the streaming path, which keeps the hot loop allocation-light.
 */
export function Markdown({ text }: { text: string }): React.ReactElement {
  const lines = text.split('\n')
  const nodes: ReactNode[] = []
  let index = 0
  let key = 0
  while (index < lines.length) {
    const line = lines[index]!
    if (line.trimStart().startsWith('```')) {
      const language = line.trim().slice(3).trim()
      const code: string[] = []
      index += 1
      while (index < lines.length && !lines[index]!.trimStart().startsWith('```')) {
        code.push(lines[index]!)
        index += 1
      }
      if (index < lines.length) index += 1
      nodes.push(
        <Box key={`code-${key}`} flexDirection="column" marginTop={1} marginBottom={1} paddingLeft={1}>
          {language !== '' ? <Text color="gray" dimColor>{language}</Text> : null}
          <Text color="cyan">{code.join('\n') || ' '}</Text>
        </Box>,
      )
      key += 1
      continue
    }
    if (/^#{1,6} /.test(line)) {
      const level = line.match(/^#+/)?.[0].length ?? 1
      const title = line.replace(/^#+\s*/, '')
      nodes.push(<Text key={`h-${key}`} bold color={level <= 2 ? 'white' : 'gray'}>{inline(title, `h-${key}`)}</Text>)
      key += 1
      index += 1
      continue
    }
    if (/^\s*([-*+]|\d+\.)\s+/.test(line)) {
      const indent = line.match(/^\s*/)?.[0].length ?? 0
      nodes.push(
        <Box key={`li-${key}`} paddingLeft={Math.max(0, Math.min(indent, 8))}>
          <Text>{inline(line.trimStart(), `li-${key}`)}</Text>
        </Box>,
      )
      key += 1
      index += 1
      continue
    }
    if (/^\s*(-{3,}|\*{3,}|_{3,})\s*$/.test(line)) {
      nodes.push(<Text key={`rule-${key}`} dimColor>────────────────────────────────</Text>)
      key += 1
      index += 1
      continue
    }
    if (/^\s*>\s?/.test(line)) {
      nodes.push(<Text key={`q-${key}`} color="gray">▎ {inline(line.replace(/^\s*>\s?/, ''), `q-${key}`)}</Text>)
      key += 1
      index += 1
      continue
    }
    nodes.push(<Text key={`p-${key}`}>{line === '' ? ' ' : inline(line, `p-${key}`)}</Text>)
    key += 1
    index += 1
  }
  return <Box flexDirection="column" paddingLeft={1}>{nodes}</Box>
}
