<script lang="ts">
  let { size = 22 }: { size?: number } = $props()
</script>

<svg width={size} height={size} viewBox="0 0 22 22" aria-hidden="true" style="flex: none">
  <path d="M2 2h8l-1 8H2z" fill="#FF9A4D" />
  <path d="M12 2h8v6l-9 3z" fill="#FF9A4D" opacity=".55" />
  <path d="M2 12h7l2 8H2z" fill="#FF9A4D" opacity=".35" />
  <path d="M11.5 12.5 20 10v10h-6.5z" fill="#FF9A4D" opacity=".8" />
</svg>
