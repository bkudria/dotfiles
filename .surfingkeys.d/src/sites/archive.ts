import { Site } from './types';

const STYLE_ID = 'surfingkeys-archive-reflow';

const SNAPSHOT_WIDTH = 1028;

const BLOCKS =
  ':is(div, section, article, main, header, footer, aside, p, figure)';

// Snapshots carry their layout as inline styles, which only !important overrides.
const REFLOW_CSS = `
  @media (max-width: ${SNAPSHOT_WIDTH - 1}px) {
    body > center > div {
      max-width: 100% !important;
      min-width: 0 !important;
    }
    #HEADER { overflow-x: auto !important; }
    #CONTENT {
      box-sizing: border-box !important;
      width: auto !important;
      margin: 0 !important;
      padding: 0 12px !important;
    }
    #CONTENT * {
      max-width: 100% !important;
      min-width: 0 !important;
    }
    #CONTENT ${BLOCKS}[style*="margin-left"] { margin-left: 0 !important; }
    #CONTENT ${BLOCKS}[style*="margin-right"] { margin-right: 0 !important; }
  }
`;

const injectReflowStyles = () => {
  if (document.getElementById(STYLE_ID)) return;
  const style = document.createElement('style');
  style.id = STYLE_ID;
  style.textContent = REFLOW_CSS;
  document.head.appendChild(style);
};

const archive: Site = {
  domain: [
    'archive.today',
    'archive.ph',
    'archive.is',
    'archive.li',
    'archive.md',
    'archive.fo',
    'archive.vn',
  ],
  onLoad: injectReflowStyles,
};

export default archive;
