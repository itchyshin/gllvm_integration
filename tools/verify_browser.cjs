#!/usr/bin/env node
// Optional local browser QA: requires Playwright and its Chromium installation.
const { chromium } = require('playwright');
const fs = require('fs');
const assert = require('assert/strict');
const path = require('path');
const base = process.argv[2] || 'http://127.0.0.1:8765/';
const pages = fs.readdirSync('tutorial').filter(p => p.endsWith('.qmd')).map(p => p.replace(/qmd$/, 'html'));
(async () => {
 const browser = await chromium.launch({headless:true, executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE || undefined});
 const report = {base, checkedAt:new Date().toISOString(), pages:[], errors:[]};
 const screenshots = '.unlazy/jae-completion/browser'; fs.mkdirSync(screenshots,{recursive:true});
 try {
  for (const width of [1400,390]) {
   const page = await browser.newPage({viewport:{width,height:900}});
   page.on('pageerror',e => report.errors.push(String(e)));
   for (const name of pages) {
    const response = await page.goto(new URL(name,base).href,{waitUntil:'networkidle',timeout:30000});
    assert.equal(response.status(),200,name);
    if (await page.locator('.math').count()) {
     await page.waitForFunction(() => !!window.MathJax?.startup?.promise,{timeout:20000});
     await page.evaluate(() => window.MathJax.startup.promise);
    }
    const state = await page.evaluate(() => ({
     width:innerWidth,scrollWidth:document.documentElement.scrollWidth,
     missingImages:[...document.querySelectorAll('main img')].filter(i=>!i.complete||!i.naturalWidth).map(i=>i.getAttribute('src')),
     missingAlt:[...document.querySelectorAll('main figure img')].filter(i=>!i.alt.trim()).map(i=>i.getAttribute('src')),
     math:document.querySelectorAll('mjx-container').length,
     mathErrors:document.querySelectorAll('mjx-merror').length,
     mainText:document.querySelector('main')?.innerText.length || 0
    }));
    assert(state.scrollWidth<=width+2,`${name} overflows at ${width}: ${state.scrollWidth}`);
    assert.equal(state.missingImages.length,0,`${name}: missing images`);
    assert.equal(state.missingAlt.length,0,`${name}: missing figure alternative text`);
    assert.equal(state.mathErrors,0,`${name}: mathematical rendering error`);
    assert(state.mainText>200,`${name}: empty page`);
    report.pages.push({name,viewport:width,...state});
    if (['framework.html','dogs.html','diagnostics.html'].includes(name)) {
     await page.screenshot({path:path.join(screenshots,`${width}-${name}.png`),fullPage:true});
     if(name==='framework.html') await page.locator('#repeatability-and-communality-answer-different-questions').screenshot({path:path.join(screenshots,`${width}-repeatability.png`)});
    }
   }
   console.log(`Browser pages PASS: ${pages.length} at ${width}px`);
   await page.close();
  }
  const page=await browser.newPage({viewport:{width:1400,height:900},acceptDownloads:true});
  await page.goto(new URL('red-knots.html',base).href,{waitUntil:'networkidle'});
  await page.getByRole('tab',{name:'gllvmTMB',exact:true}).first().click();
  assert.equal(await page.getByRole('tab',{name:'gllvmTMB',exact:true}).first().getAttribute('aria-selected'),'true');
  // The chapter's package tab is far down the page; return to the header.
  await page.evaluate(() => window.scrollTo({top:0,behavior:'instant'}));
  await page.waitForFunction(() => document.querySelector('#quarto-header').getBoundingClientRect().top >= 0);
  await page.locator('#nav-menu-core-lessons').click();
  await page.locator('[aria-labelledby="nav-menu-core-lessons"]').getByRole('link',{name:'Dogs',exact:true}).click();
  assert(page.url().endsWith('/dogs.html'));
  await page.goto(new URL('downloads.html',base).href,{waitUntil:'networkidle'});
  const downloadPromise=page.waitForEvent('download');
  await page.getByRole('link',{name:'complete reproducibility bundle',exact:true}).click();
  const download=await downloadPromise;
  assert.equal(await download.failure(),null);
  report.interactions={packageTab:'PASS',navigation:'PASS',bundleDownload:'PASS'};
  const phone=await browser.newPage({viewport:{width:390,height:900}});
  await phone.goto(new URL('dogs.html',base).href,{waitUntil:'networkidle'});
  await phone.locator('a.lightbox').first().click();
  assert(await phone.locator('.glightbox-container').isVisible(),'Mobile figure lightbox did not open');
  await phone.locator('.gclose').click();
  const popupPromise=phone.waitForEvent('popup');
  await phone.getByRole('link',{name:'Open full-size figure',exact:true}).first().click();
  const popup=await popupPromise;
  await popup.waitForLoadState();
  assert(popup.url().endsWith('dogs_correlation_heatmap.png'),'Full-size figure link is incorrect');
  await popup.close(); await phone.close();
  report.interactions.mobileLightbox='PASS';
  report.interactions.fullSizeFigure='PASS';
  assert.equal(report.errors.length,0,'Browser JavaScript errors');
  report.status='PASS';
 } catch(e) { report.status='FAIL';report.failure=String(e);throw e; }
 finally {
  fs.writeFileSync('docs/dev-log/jae-completion/browser-audit.json',JSON.stringify(report,null,2)+'\n');
  await browser.close();
 }
 console.log('BROWSER_PASS: desktop/mobile layout, equations, images, tabs, navigation and actual download');
})().catch(e=>{console.error(e);process.exitCode=1;});
