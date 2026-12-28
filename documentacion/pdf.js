// Pasa el HTML a PDF y pone los números de página en el contenido.
const { chromium } = require('playwright'); const path = require('path'); const { execFileSync } = require('child_process');
(async () => {
  const html = path.resolve(process.argv[2]), pdf = html.replace(/html$/, 'pdf');
  const b = await chromium.launch(); const p = await b.newPage(); await p.goto('file://' + html); await p.emulateMedia({ media: 'print' });
  // Los bloques cortos no se parten entre dos páginas
  await p.evaluate(() => { document.querySelectorAll('pre').forEach(e => { if (e.textContent.trim().split('\n').length <= 16) e.classList.add('corto'); });
    document.querySelectorAll('p').forEach(e => { if (e.textContent.startsWith('Para adaptar a tus')) e.classList.add('sigue'); }); });
  const op = { path: pdf, preferCSSPageSize: true, printBackground: true, outline: true, tagged: true, displayHeaderFooter: true, headerTemplate: '<span></span>',
    footerTemplate: '<div style="font:8px Arial;color:#5c6a6f;width:100%;padding:0 20mm;display:flex;justify-content:space-between"><span>Respectrales</span><span class="pageNumber"></span></div>' };
  await p.evaluate(() => document.querySelectorAll('#TOC a').forEach(a => { const s = document.createElement('span'); s.className = 'pag'; s.textContent = '00'; a.append(s);
    const d = document.getElementById(decodeURIComponent(a.hash.slice(1))); if (d && (d.classList.contains('parte') || d.querySelector(':scope > h1.parte'))) a.classList.add('p-parte'); }));
  await p.pdf(op);
  const pag = JSON.parse(execFileSync('python3', ['-I', path.join(__dirname, 'paginas.py'), pdf]).toString());
  const falta = await p.evaluate(m => { const f = []; document.querySelectorAll('#TOC a').forEach(a => { const n = m[decodeURIComponent(a.hash.slice(1))]; if (!n) f.push(a.hash); a.querySelector('.pag').textContent = n || ''; }); return f; }, pag);
  if (falta.length) console.log('Sin página:', falta.join(' '));
  await p.pdf(op); await b.close(); console.log(pdf);
})();
