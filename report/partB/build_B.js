const fs = require('fs');
const path = require('path');
const D = require('docx');
const { Document, Packer, Paragraph, TextRun, HeadingLevel, Table, TableRow, TableCell, WidthType,
  ShadingType, AlignmentType, ImageRun, BorderStyle, LevelFormat, Footer, PageNumber,
  TableOfContents } = D;

const SRC = process.argv[2], OUT = process.argv[3];
const lines = fs.readFileSync(SRC, 'utf8').split('\n');
const BASE = path.dirname(SRC);
const FONT = 'Calibri', MONO = 'Consolas';
const CONTENT_W = 11906 - 2 * 1247;   // A4, 2.2 cm margins (DXA)

function pngSize(file) {
  const b = fs.readFileSync(file);
  return { w: b.readUInt32BE(16), h: b.readUInt32BE(20), data: b };
}

// ---------- inline markdown: **bold**, *italic*, `code`
function runs(text, base = {}) {
  const out = [];
  const re = /(\*\*[^*]+\*\*|`[^`]+`|\*[^*\s][^*]*\*)/g;
  let last = 0, m;
  while ((m = re.exec(text))) {
    if (m.index > last) out.push(new TextRun({ text: text.slice(last, m.index), ...base }));
    const t = m[0];
    if (t.startsWith('**')) out.push(new TextRun({ text: t.slice(2, -2), bold: true, ...base }));
    else if (t.startsWith('`')) out.push(new TextRun({ text: t.slice(1, -1), font: MONO, size: (base.size || 22) - 2, ...(base.bold ? { bold: true } : {}) }));
    else out.push(new TextRun({ text: t.slice(1, -1), italics: true, ...base }));
    last = m.index + t.length;
  }
  if (last < text.length) out.push(new TextRun({ text: text.slice(last), ...base }));
  return out;
}

const children = [];
let numInstance = 0, figNo = 0, tabNo = 0;

function para(text, opts = {}) {
  children.push(new Paragraph({ children: runs(text), spacing: { after: 120, line: 276 }, alignment: AlignmentType.JUSTIFIED, ...opts }));
}

function table(rows) {
  const cells = rows.map(r => r.replace(/^\|/, '').replace(/\|\s*$/, '').split('|').map(c => c.trim()));
  const head = cells[0], body = cells.slice(2).filter(r => r.some(c => c !== ''));
  const n = head.length;
  const fs_ = n >= 8 ? 15 : n >= 6 ? 16 : 18;     // half-points
  // column widths proportional to sqrt of longest text
  const len = Array(n).fill(4);
  [head, ...body].forEach(r => r.forEach((c, i) => { if (i < n) len[i] = Math.max(len[i], Math.min(c.length, 60)); }));
  const wt = len.map(l => Math.sqrt(l));
  const sum = wt.reduce((a, b) => a + b, 0);
  let widths = wt.map(w => Math.floor(CONTENT_W * w / sum));
  widths[n - 1] += CONTENT_W - widths.reduce((a, b) => a + b, 0);
  const border = { style: BorderStyle.SINGLE, size: 4, color: 'BFBFBF' };
  const borders = { top: border, bottom: border, left: border, right: border };
  const mk = (r, isHead) => new TableRow({
    tableHeader: isHead, cantSplit: true,
    children: Array.from({ length: n }, (_, i) => new TableCell({
      width: { size: widths[i], type: WidthType.DXA }, borders,
      shading: isHead ? { type: ShadingType.CLEAR, color: 'auto', fill: 'DCE6F1' } : undefined,
      margins: { top: 40, bottom: 40, left: 80, right: 80 },
      children: [new Paragraph({ spacing: { after: 0 }, children: runs(r[i] || '', { size: fs_, ...(isHead ? { bold: true } : {}) }) })],
    })),
  });
  children.push(new Table({ width: { size: CONTENT_W, type: WidthType.DXA }, columnWidths: widths,
    rows: [mk(head, true), ...body.map(r => mk(r, false))] }));
  children.push(new Paragraph({ spacing: { after: 120 }, children: [] }));
}

function image(caption, widthIn, file, nextIsImage) {
  const p = path.join(BASE, file);
  if (!fs.existsSync(p)) { console.error('missing image', p); return; }
  const { w, h, data } = pngSize(p);
  const wpx = widthIn * 96, hpx = wpx * h / w;
  children.push(new Paragraph({ alignment: AlignmentType.CENTER, keepNext: !!caption || !!nextIsImage, spacing: { before: 60, after: caption ? 40 : 120 },
    children: [new ImageRun({ type: 'png', data, transformation: { width: Math.round(wpx), height: Math.round(hpx) },
      altText: { title: caption || 'equation', description: caption || 'equation', name: path.basename(file) } })] }));
  if (caption) {
    figNo++;
    children.push(new Paragraph({ alignment: AlignmentType.CENTER, spacing: { after: 200 },
      children: [new TextRun({ text: `Σχήμα ${figNo}. `, bold: true, size: 18 }), ...runs(caption, { size: 18, italics: true })] }));
  }
}

function code(block) {
  block.forEach((l, i) => children.push(new Paragraph({
    spacing: { after: 0, line: 240, before: i === 0 ? 60 : 0 },
    shading: { type: ShadingType.CLEAR, color: 'auto', fill: 'F3F3F3' },
    border: i === 0 ? { top: { style: BorderStyle.SINGLE, size: 4, color: 'D0D0D0', space: 4 } } :
      i === block.length - 1 ? { bottom: { style: BorderStyle.SINGLE, size: 4, color: 'D0D0D0', space: 4 } } : undefined,
    keepLines: true, keepNext: i < block.length - 1 && block.length < 30,
    children: [new TextRun({ text: l.length ? l : ' ', font: MONO, size: 16 })],
  })));
  children.push(new Paragraph({ spacing: { after: 120 }, children: [] }));
}

let i = 0, lastListRef = null, listInst = 0;
while (i < lines.length) {
  let l = lines[i];
  if (l.trim() === '') { i++; continue; }
  if (l.startsWith('# ')) {
    children.push(new Paragraph({ heading: HeadingLevel.TITLE, alignment: AlignmentType.CENTER, children: [new TextRun(l.slice(2))] }));
    i++; continue;
  }
  if (l.startsWith('@@SUB ')) {
    children.push(new Paragraph({ alignment: AlignmentType.CENTER, spacing: { after: 80 }, children: [new TextRun({ text: l.slice(6), size: 22, color: '555555' })] }));
    if (!(lines[i + 1] || '').startsWith('@@SUB')) {
      children.push(new Paragraph({ spacing: { before: 240 }, children: [new TextRun({ text: 'Περιεχόμενα', bold: true, size: 26 })] }));
      children.push(new TableOfContents('Περιεχόμενα', { hyperlink: true, headingStyleRange: '1-2' }));
    }
    i++; continue;
  }
  if (l.startsWith('## ')) { children.push(new Paragraph({ heading: HeadingLevel.HEADING_1, children: [new TextRun(l.slice(3))] })); i++; continue; }
  if (l.startsWith('### ')) { children.push(new Paragraph({ heading: HeadingLevel.HEADING_2, children: [new TextRun(l.slice(4))] })); i++; continue; }
  if (l.startsWith('```')) {
    const blk = []; i++;
    while (i < lines.length && !lines[i].startsWith('```')) blk.push(lines[i++]);
    i++; code(blk); continue;
  }
  let m = l.match(/^!\[(.*?)\|([\d.]+)\]\((.+)\)\s*$/);
  if (m) { image(m[1], parseFloat(m[2]), m[3], (lines[i + 1] || '').startsWith('![')); i++; continue; }
  if (l.startsWith('|')) {
    const rows = [];
    while (i < lines.length && lines[i].startsWith('|')) rows.push(lines[i++]);
    table(rows); continue;
  }
  // lists (bullets "- " / numbered "1. "), with nesting by indentation
  if (/^\s*(- |\d+\. )/.test(l)) {
    listInst++;
    while (i < lines.length) {
      l = lines[i];
      if (l.trim() === '') {
        // continuation paragraph inside list (indented) or end
        const nx = lines[i + 1] || '';
        if (/^\s{2,}\S/.test(nx) && !/^\s*(- |\d+\. )/.test(nx)) {
          children.push(new Paragraph({ children: runs(nx.trim()), indent: { left: 720 }, spacing: { after: 120 } }));
          i += 2; continue;
        }
        if (/^\s*(- |\d+\. )/.test(nx)) { i++; continue; }
        break;
      }
      const mm = l.match(/^(\s*)(- |\d+\. )(.*)$/);
      if (!mm) break;
      const level = Math.min(2, Math.floor(mm[1].length / 2));
      const numbered = /\d/.test(mm[2]);
      children.push(new Paragraph({
        numbering: numbered ? { reference: 'nums', level, instance: listInst } : { reference: 'bullets', level },
        spacing: { after: 60, line: 264 }, children: runs(mm[3]) }));
      i++;
    }
    children.push(new Paragraph({ spacing: { after: 60 }, children: [] }));
    continue;
  }
  let j = i + 1; while (j < lines.length && lines[j].trim() === '') j++;
  const nx = lines[j] || '';
  const keep = nx.startsWith('|') || nx.startsWith('```') || nx.startsWith('![') || /^\s*(- |\d+\. )/.test(nx);
  para(l.trim(), keep ? { keepNext: true } : {});
  i++;
}

const bulletLevels = [0, 1, 2].map(lv => ({ level: lv, format: LevelFormat.BULLET, text: ['•', '–', '·'][lv], alignment: AlignmentType.LEFT,
  style: { paragraph: { indent: { left: 360 + 360 * lv, hanging: 260 } } } }));
const numLevels = [0, 1, 2].map(lv => ({ level: lv, format: lv === 0 ? LevelFormat.DECIMAL : LevelFormat.BULLET, text: lv === 0 ? '%1.' : '–',
  alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 360 + 360 * lv, hanging: 300 } } } }));

const doc = new Document({
  creator: 'Δημήτρης Παπακωνσταντίνου', title: 'Μέρος Β – KPCA + LDA', language: 'el-GR',
  features: { updateFields: true },
  styles: {
    default: { document: { run: { font: FONT, size: 22, language: { value: 'el-GR' } } } },
    paragraphStyles: [
      { id: 'Title', name: 'Title', basedOn: 'Normal', run: { font: FONT, size: 36, bold: true, color: '1F3864' }, paragraph: { spacing: { before: 0, after: 200 }, keepNext: true } },
      { id: 'Heading1', name: 'Heading 1', basedOn: 'Normal', next: 'Normal', quickFormat: true, run: { font: FONT, size: 30, bold: true, color: '1F3864' }, paragraph: { spacing: { before: 360, after: 140 }, keepNext: true, outlineLevel: 0 } },
      { id: 'Heading2', name: 'Heading 2', basedOn: 'Normal', next: 'Normal', quickFormat: true, run: { font: FONT, size: 25, bold: true, color: '2E5496' }, paragraph: { spacing: { before: 240, after: 100 }, keepNext: true, outlineLevel: 1 } },
    ],
  },
  numbering: { config: [{ reference: 'bullets', levels: bulletLevels }, { reference: 'nums', levels: numLevels }] },
  sections: [{
    properties: { page: { size: { width: 11906, height: 16838 }, margin: { top: 1247, bottom: 1247, left: 1247, right: 1247 } } },
    footers: { default: new Footer({ children: [new Paragraph({ alignment: AlignmentType.CENTER, children: [new TextRun({ children: [PageNumber.CURRENT], size: 18 })] })] }) },
    children,
  }],
});
Packer.toBuffer(doc).then(b => { fs.writeFileSync(OUT, b); console.log('ok', figNo, 'figures'); });
