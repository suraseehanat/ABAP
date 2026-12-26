// Chromium for check.js and breaks.js. Playwright is large and only needed for them, so it is not in package.json.
try{ module.exports=require('playwright').chromium; }
catch{ console.log('This needs Playwright, see README.md: npm install --no-save playwright'); process.exit(1); }
