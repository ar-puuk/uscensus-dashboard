<script lang="ts" module>
  // Every icon in the app is a Lucide icon (https://lucide.dev), imported one by one so only these ship.
  import ArrowLeft from '@lucide/svelte/icons/arrow-left'
  import ArrowRight from '@lucide/svelte/icons/arrow-right'
  import Book from '@lucide/svelte/icons/book'
  import ChartColumn from '@lucide/svelte/icons/chart-column'
  import Check from '@lucide/svelte/icons/check'
  import ChevronDown from '@lucide/svelte/icons/chevron-down'
  import ChevronLeft from '@lucide/svelte/icons/chevron-left'
  import ChevronRight from '@lucide/svelte/icons/chevron-right'
  import Command from '@lucide/svelte/icons/command'
  import Copy from '@lucide/svelte/icons/copy'
  import Database from '@lucide/svelte/icons/database'
  import Download from '@lucide/svelte/icons/download'
  import ExternalLink from '@lucide/svelte/icons/external-link'
  import Eye from '@lucide/svelte/icons/eye'
  import File from '@lucide/svelte/icons/file'
  import GripVertical from '@lucide/svelte/icons/grip-vertical'
  import Info from '@lucide/svelte/icons/info'
  import KeyRound from '@lucide/svelte/icons/key-round'
  import Layers from '@lucide/svelte/icons/layers'
  import Lock from '@lucide/svelte/icons/lock'
  import MapPin from '@lucide/svelte/icons/map-pin'
  import Maximize from '@lucide/svelte/icons/maximize'
  import Minus from '@lucide/svelte/icons/minus'
  import Moon from '@lucide/svelte/icons/moon'
  import PenLine from '@lucide/svelte/icons/pen-line'
  import Play from '@lucide/svelte/icons/play'
  import Plus from '@lucide/svelte/icons/plus'
  import RotateCw from '@lucide/svelte/icons/rotate-cw'
  import Save from '@lucide/svelte/icons/save'
  import Search from '@lucide/svelte/icons/search'
  import SlidersVertical from '@lucide/svelte/icons/sliders-vertical'
  import Sparkles from '@lucide/svelte/icons/sparkles'
  import ArrowLeftRight from '@lucide/svelte/icons/arrow-left-right'
  import Sun from '@lucide/svelte/icons/sun'
  import Table from '@lucide/svelte/icons/table'
  import Target from '@lucide/svelte/icons/target'
  import Trash from '@lucide/svelte/icons/trash'
  import TriangleAlert from '@lucide/svelte/icons/triangle-exclamation-point'
  import Upload from '@lucide/svelte/icons/upload'
  import X from '@lucide/svelte/icons/x'

  const ICONS = {
    check: Check,
    grip: GripVertical,
    cmd: Command,
    play: Play,
    chart: ChartColumn,
    target: Target,
    chev: ChevronRight,
    chevd: ChevronDown,
    chevl: ChevronLeft,
    upload: Upload,
    download: Download,
    layers: Layers,
    search: Search,
    lock: Lock,
    sun: Sun,
    moon: Moon,
    info: Info,
    alert: TriangleAlert,
    file: File,
    plus: Plus,
    minus: Minus,
    fit: Maximize,
    sliders: SlidersVertical,
    table: Table,
    book: Book,
    db: Database,
    x: X,
    copy: Copy,
    arrow: ArrowRight,
    arrowl: ArrowLeft,
    pin: MapPin,
    refresh: RotateCw,
    eye: Eye,
    key: KeyRound,
    ext: ExternalLink,
    edit: PenLine,
    trash: Trash,
    save: Save,
    spark: Sparkles,
    swap: ArrowLeftRight,
  }
  export type IconName = keyof typeof ICONS
</script>

<script lang="ts">
  let { name, size = 16 }: { name: IconName; size?: number } = $props()
  const Lucide = $derived(ICONS[name])
</script>

<Lucide {size} strokeWidth={1.75} aria-hidden="true" style="flex: none" />
