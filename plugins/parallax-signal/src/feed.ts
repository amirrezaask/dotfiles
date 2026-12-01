export type Session = { id: string; updatedAt: number; displayTitle: string; running?: boolean };
export type Snapshot = { phase: 'pending' | 'ready'; byId: Record<string, Session> };
export type Signal = { time: number; label: string; detail: string };

// Catalog recency is historical; status transitions only have a client observation time.
export function changes(previous: Snapshot | undefined, next: Snapshot, now: number): Signal[] {
  if (next.phase !== 'ready') return [];
  const events: Signal[] = [];
  const rows = Object.values(next.byId);
  for (const row of rows) {
    const old = previous?.byId[row.id];
    const push = (time: number, label: string) => events.push({ time, label, detail: row.displayTitle || row.id });
    if (!old && previous) push(now, 'Session listed');
    else if (old && old.running !== row.running && typeof row.running === 'boolean') push(now, row.running ? 'Session running' : 'Session idle');
    else if (row.updatedAt > (old?.updatedAt ?? 0)) push(row.updatedAt, 'Session activity');
  }
  if (!previous) events.push({ time: now, label: 'Catalog synchronized', detail: rows.length + (rows.length === 1 ? ' session in Harness' : ' sessions in Harness') });
  return events;
}
