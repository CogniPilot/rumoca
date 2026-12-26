import assert from 'node:assert/strict';

// Exercise the published wheel inside Pyodide. A wheel can import successfully
// and still fail when a Modelica call first needs the compiler's worker pool.
export async function checkFlightLab(page, url) {
    const notebook = await page.request.get(new URL('jupyterlite/files/F16-flight-control.ipynb', url).href);
    assert.ok(notebook.ok(), 'The F-16 lab must publish its notebook');
    const code = (await notebook.json()).cells.filter(c => c.cell_type === 'code');
    const plots = code.filter(c => c.source.join('').includes('plt.show()')).length;
    assert.ok(plots > 0);
    await page.goto(url);
    await page.locator('.jp-Notebook').waitFor({timeout: 90000});
    await page.getByRole('menuitem', {name:'Run', exact:true}).click();
    await page.locator('.lm-Menu-itemLabel').getByText('Run All Cells', {exact:true}).click();

    const result = await page.waitForFunction(({count, plots}) => {
        const text = [...document.querySelectorAll('.jp-OutputArea')].map(o => o.textContent).join('\n');
        if (text.includes('Traceback')) return {error:text.slice(-2400)};
        const prompts = [...document.querySelectorAll('.jp-InputPrompt')].map(e => e.textContent.trim());
        if (!document.body.innerText.includes('Python (Pyodide) | Idle') || !prompts.includes('[' + count + ']:')) return;
        const images = [...document.querySelectorAll('.jp-RenderedImage img')];
        if (images.length < plots || !images.every(img => img.complete)) return;
        return {
            text,
            prompts:prompts.filter(p => p),
            charts:images.filter(img => img.naturalWidth > 100 && !img.closest('.jp-mod-outputsScrolled')).length,
        };
    }, {count:code.length, plots}, {timeout:360000});
    const finished = await result.jsonValue();
    assert.ifError(finished.error && new Error(finished.error));
    assert.deepEqual(finished.prompts, code.map((_,i) => '[' + (i+1) + ']:'));
    assert.match(finished.text, /Modelica returned/);
    assert.match(finished.text, /Phase margin \d+\.\d+ deg/);
    assert.equal(finished.charts, plots);
    return code.length;
}
