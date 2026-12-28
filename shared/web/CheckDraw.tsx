// A checkmark that draws itself: the "it worked" beat after a save.
export default function CheckDraw({ size = 14, color = 'currentColor' }: { size?: number; color?: string }) {
  return (
    <svg className="vs-check" width={size} height={size} viewBox="0 0 24 24" fill="none" aria-hidden>
      <circle cx="12" cy="12" r="11" stroke={color} strokeOpacity={0.35} strokeWidth="2" />
      <path d="M7 12.5l3.2 3.2L17 9" stroke={color} strokeWidth="2.4" strokeLinecap="round" strokeLinejoin="round" />
    </svg>
  )
}
