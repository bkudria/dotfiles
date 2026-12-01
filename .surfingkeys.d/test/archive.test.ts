import archive from '../src/sites/archive';
import { matchesHostname } from '../src/sites';

const STYLE_ID = 'surfingkeys-archive-reflow';

const styles = () => document.querySelectorAll(`#${STYLE_ID}`);

describe('archive', () => {
  beforeEach(() => styles().forEach(style => style.remove()));

  it.each([
    'archive.today',
    'archive.ph',
    'archive.is',
    'archive.li',
    'archive.md',
    'archive.fo',
    'archive.vn',
  ])('applies to %s', hostname => {
    expect(matchesHostname(archive, hostname)).toBe(true);
  });

  it('releases the snapshot width only when the window is narrower than it', () => {
    archive.onLoad?.();

    const sheet = (styles()[0] as HTMLStyleElement).sheet as CSSStyleSheet;
    const rules = Array.from(sheet.cssRules) as CSSMediaRule[];

    expect(rules.map(rule => rule.media?.mediaText)).toEqual([
      '(max-width: 1027px)',
    ]);
  });

  it('adds its stylesheet once when loaded repeatedly', () => {
    archive.onLoad?.();
    archive.onLoad?.();

    expect(styles().length).toBe(1);
  });
});
