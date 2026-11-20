import { CircleDashed } from 'lucide-react'
import type { ItemInfo } from '../../shared/types'
import { Marked } from './components/ui/Marked'

/**
 * A task as it shows where another mentions it (in its parent's chat): its first line, with a pending ring. `find` is
 * marked in its title.
 */
export function TaskCard({ info: e, find }: { info: ItemInfo; find?: string }) {
  return (
    <span className="task-card pending">
      <CircleDashed className="icon" aria-label="Task" />
      <span className="task-card-title"><Marked text={e.summary.split('\n')[0]} phrase={find} /></span>
    </span>
  )
}
