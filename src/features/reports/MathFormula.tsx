import { useEffect, useRef } from 'react';
import katex from 'katex';

interface MathFormulaProps {
  tex: string;
  display?: boolean;
  className?: string;
}

export function MathFormula({ tex, display = false, className = '' }: MathFormulaProps) {
  const ref = useRef<HTMLSpanElement | null>(null);

  useEffect(() => {
    const el = ref.current;
    if (!el) return;
    katex.render(tex, el, {
      displayMode: display,
      throwOnError: false,
      strict: 'ignore',
      trust: false,
    });
  }, [tex, display]);

  if (display) {
    return (
      <div className={`my-4 overflow-x-auto rounded-lg border border-border bg-surface px-4 py-3 text-center ${className}`}>
        <span ref={ref} aria-label={tex} />
      </div>
    );
  }
  return <span ref={ref} aria-label={tex} className={className} />;
}
