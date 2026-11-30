const NS = 'http://www.w3.org/2000/svg';
const PAD = 24;

/** Presentation properties copied from the page's stylesheet into the exported file. */
const PROPS = [
  'fill', 'fill-opacity', 'stroke', 'stroke-width', 'stroke-dasharray', 'stroke-opacity', 'stroke-linecap',
  'stroke-linejoin', 'opacity', 'font-family', 'font-size', 'font-weight', 'font-style', 'text-decoration-line',
  'text-decoration-style', 'text-decoration-color', 'paint-order',
];

/** Elements that only exist for interaction or animation. */
const SKIP = ['pulse', 'fold-toggle'];

/**
 * A standalone SVG document of the drawn tree in `content` (in layout
 * coordinates, cropped to `box`), with the computed styles inlined so it looks
 * the same outside the page.
 */
export function treeSvg(
  content: SVGGElement,
  box: { x0: number; x1: number; y0: number; y1: number },
  background: string,
): string {
  const width = Math.ceil(box.x1 - box.x0 + 2 * PAD);
  const height = Math.ceil(box.y1 - box.y0 + 2 * PAD);
  const svg = document.createElementNS(NS, 'svg');
  svg.setAttribute('xmlns', NS);
  svg.setAttribute('width', String(width));
  svg.setAttribute('height', String(height));
  svg.setAttribute('viewBox', `${box.x0 - PAD} ${box.y0 - PAD} ${width} ${height}`);

  const bg = document.createElementNS(NS, 'rect');
  bg.setAttribute('x', String(box.x0 - PAD));
  bg.setAttribute('y', String(box.y0 - PAD));
  bg.setAttribute('width', String(width));
  bg.setAttribute('height', String(height));
  bg.setAttribute('fill', background);
  svg.appendChild(bg);

  const copy = content.cloneNode(true) as SVGGElement;
  copy.removeAttribute('transform');
  const drop: Element[] = [];
  const inline = (from: Element, to: Element) => {
    const style = getComputedStyle(from);
    if (
      style.display === 'none' ||
      SKIP.some((c) => from.classList.contains(c)) ||
      from.tagName === 'title' ||
      Number(style.opacity) < 0.02
    ) {
      drop.push(to);
      return;
    }
    to.setAttribute('style', PROPS.map((p) => `${p}:${style.getPropertyValue(p)}`).join(';'));
    to.removeAttribute('class');
    for (const a of [...to.attributes]) if (a.name.startsWith('data-')) to.removeAttribute(a.name);
    [...from.children].forEach((c, i) => inline(c, to.children[i]));
  };
  inline(content, copy);
  copy.removeAttribute('style');
  drop.forEach((el) => el.remove());
  svg.appendChild(copy);
  return new XMLSerializer().serializeToString(svg);
}
