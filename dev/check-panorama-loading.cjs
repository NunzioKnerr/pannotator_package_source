// Manual Windows integration check: node dev/check-panorama-loading.cjs
// Installs this source into a temporary R library and tests its normal KMZ UI
// in native Chromium, with HTTP disk caching left enabled.
const assert = require('node:assert/strict')
const fs = require('node:fs')
const path = require('node:path')
const os = require('node:os')
const net = require('node:net')
const http = require('node:http')
const { spawn, spawnSync } = require('node:child_process')
const wait = ms => new Promise(resolve => setTimeout(resolve, ms))
const sourceRoot = process.env.PANNOTATOR_SOURCE_ROOT || path.resolve(__dirname, '..')
const output = path.join(sourceRoot, 'dev', 'panorama-loading-result.json')
const rscript = process.env.PANNOTATOR_RSCRIPT || 'C:/Program Files/R/R-4.6.2/bin/Rscript.exe'
const runtime = process.env.PANNOTATOR_TEST_RUNTIME || path.resolve(sourceRoot, '../pannotator_standalone/dist/pannotator-win32-x64-1.1.1')
const libraries = [process.env.PANNOTATOR_R_LIBRARY || 'C:/Users/kne01b/AppData/Local/R/win-library/4.6', path.join(runtime, 'resources/app/r-win/library')]
const kmz = process.env.PANNOTATOR_TEST_KMZ || path.resolve(sourceRoot, '../pannotator_standalone/Black_Mountain/Interval_20260204_145018_20m_apart.kmz')
const until = async (fn, message, attempts = 240) => {
  for (let index = 0; index < attempts; index++) {
    const value = await fn()
    if (value) return value
    await wait(250)
  }
  throw new Error(message)
}
const freePort = () => new Promise(resolve => {
  const server = net.createServer()
  server.listen(0, '127.0.0.1', () => { const port = server.address().port; server.close(() => resolve(port)) })
})

async function orchestrate() {
  assert.equal(process.platform, 'win32', 'This runner stages the Windows Electron runtime')
  const fixture = fs.mkdtempSync(path.join(os.tmpdir(), 'pannotator-source-panorama-'))
  let child
  try {
    const library = path.join(fixture, 'library')
    fs.mkdirSync(library)
    const env = { ...process.env, TEMP: fixture, TMP: fixture, TMPDIR: fixture,
      R_USER_CONFIG_DIR: path.join(fixture, 'config'), R_USER_DATA_DIR: path.join(fixture, 'data'),
      PANNOTATOR_SOURCE_ROOT: sourceRoot, PANNOTATOR_SOURCE_FIXTURE: fixture }
    delete env.ELECTRON_RUN_AS_NODE
    const rpaths = libraries.map(value => JSON.stringify(value.replaceAll('\\', '/'))).join(',')
    const install = `.libPaths(c(${rpaths})); Sys.setenv(R_LIBS=paste(.libPaths(),collapse=";")); install.packages(${JSON.stringify(sourceRoot.replaceAll('\\', '/'))},repos=NULL,type="source",lib=${JSON.stringify(library.replaceAll('\\', '/'))},INSTALL_opts="--no-multiarch")`
    console.log('Installing unchanged-version package into an isolated library')
    const installation = spawnSync(rscript, ['--vanilla', '-e', install], { env, windowsHide: true, encoding: 'utf8', timeout: 180000 })
    fs.writeFileSync(path.join(fixture, 'install.log'), (installation.stdout || '') + (installation.stderr || ''))
    if (installation.status !== 0 || !fs.existsSync(path.join(library, 'pannotator', 'DESCRIPTION'))) {
      throw new Error(`Package installation failed: ${installation.error || installation.stderr}`)
    }
    const appDirectory = path.join(fixture, 'resources', 'app')
    fs.mkdirSync(appDirectory, { recursive: true })
    fs.mkdirSync(path.join(fixture, 'locales'))
    for (const entry of fs.readdirSync(runtime, { withFileTypes: true })) {
      if (!entry.isFile()) continue
      const original = path.join(runtime, entry.name), target = path.join(fixture, entry.name)
      try { fs.linkSync(original, target) } catch (_) { fs.copyFileSync(original, target) }
    }
    fs.copyFileSync(path.join(runtime, 'locales', 'en-US.pak'), path.join(fixture, 'locales', 'en-US.pak'))
    fs.copyFileSync(__filename, path.join(appDirectory, 'main.cjs'))
    fs.writeFileSync(path.join(appDirectory, 'package.json'), JSON.stringify({ name: 'pannotator-source-test', version: '0.0.1', main: 'main.cjs' }))
    fs.writeFileSync(path.join(fixture, 'project.yml'), 'projectFolder: "."\naskGuidedTourOnStartup: false\n')
    fs.writeFileSync(path.join(fixture, 'username_lookup.csv'), 'user_name,value\nSource Test,Source Test\n')
    const program = [
      `.libPaths(c(${JSON.stringify(library.replaceAll('\\', '/'))},${rpaths}))`,
      'stopifnot(as.character(utils::packageVersion("pannotator")) == "1.1.1")',
      'options(shiny.maxRequestSize=20000*1024^2, shiny.launch.browser=FALSE)',
      'app <- pannotator::run_app(projectSettingsFile=file.path(Sys.getenv("PANNOTATOR_SOURCE_FIXTURE"),"project.yml"))',
      'shiny::runApp(app,host="127.0.0.1",port=as.integer(Sys.getenv("PANNOTATOR_SOURCE_PORT")),launch.browser=FALSE)'
    ].join('\n')
    fs.writeFileSync(path.join(fixture, 'server.R'), program)
    const debugPort = await freePort()
    console.log(`Native diagnostic CDP port: ${debugPort}`)
    child = spawn(path.join(fixture, 'pannotator.exe'), [`--remote-debugging-port=${debugPort}`, `--user-data-dir=${path.join(fixture, 'electron')}`, '--no-first-run'],
      { env, cwd: fixture, windowsHide: true, stdio: ['ignore', 'pipe', 'pipe'] })
    child.stdout.on('data', value => process.stdout.write(value))
    child.stderr.on('data', value => process.stderr.write(value))
    await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(new Error('Source panorama integration test exceeded five minutes')), 300000)
      child.once('error', reject)
      child.once('exit', code => { clearTimeout(timer); code === 0 ? resolve() : reject(new Error(`Native check failed with exit code ${code}; see ${output}`)) })
    })
    const result = JSON.parse(fs.readFileSync(output, 'utf8'))
    assert.equal(result.passed, true)
    console.log(JSON.stringify({ passed: result.passed, packageVersion: result.packageVersion, images: result.images.length, output }))
  } finally {
    if (child && child.exitCode === null) spawnSync('taskkill', ['/PID', String(child.pid), '/T', '/F'], { windowsHide: true })
    const resolved = fs.realpathSync(fixture)
    assert.equal(path.dirname(resolved), fs.realpathSync(os.tmpdir()))
    assert.ok(path.basename(resolved).startsWith('pannotator-source-panorama-'))
    fs.rmSync(resolved, { recursive: true, force: true, maxRetries: 8, retryDelay: 500 })
  }
}

async function nativeCheck() {
  const { app, BrowserWindow, session } = require('electron')
  const fixture = process.env.PANNOTATOR_SOURCE_FIXTURE
  const result = { startedAt: new Date().toISOString(), packageVersion: '1.1.1', sourceRoot, kmz,
    electron: process.versions.electron, diskCacheDisabled: app.commandLine.hasSwitch('disable-http-cache'),
    images: [], responses: [], failures: [], passed: false }
  let server, win, serverOutput = ''
  try {
    assert.equal(result.diskCacheDisabled, false, 'Source fix must work with default browser disk caching')
    const port = await freePort()
    const env = { ...process.env, PANNOTATOR_SOURCE_PORT: String(port) }
    server = spawn(rscript, ['--vanilla', path.join(fixture, 'server.R')], { env, windowsHide: true, stdio: ['ignore', 'pipe', 'pipe'] })
    server.on('error', error => { serverOutput += String(error) })
    const logServer = value => {
      serverOutput += value
      fs.appendFileSync(path.join(fixture, 'server.log'), value)
    }
    server.stdout.on('data', logServer)
    server.stderr.on('data', logServer)
    const origin = `http://127.0.0.1:${port}`
    await app.whenReady()
    console.log(`Waiting for installed R package at ${origin}`)
    await until(async () => {
      if (server.exitCode !== null) throw new Error(`R app exited with code ${server.exitCode}: ${serverOutput}`)
      return new Promise(resolve => {
        const request = http.request(origin, { method: 'HEAD' }, response => {
          response.resume()
          resolve(response.statusCode === 200)
        })
        request.on('error', () => resolve(false))
        request.setTimeout(3000, () => { request.destroy(); resolve(false) })
        request.end()
      })
    }, 'Installed R package app did not start', 480)
    console.log('R package is responding; opening its browser UI')
    win = new BrowserWindow({ show: true, width: 1400, height: 950,
      webPreferences: { nodeIntegration: false, contextIsolation: true, backgroundThrottling: false } })
    // Start a renderer before enabling debugger domains; their commands wait
    // for that renderer and must not block the first navigation.
    win.loadURL(origin).catch(error => { result.navigationError = String(error) })
    const debuggerAPI = win.webContents.debugger
    debuggerAPI.attach('1.3')
    const requestUrls = new Map()
    debuggerAPI.on('message', (_event, method, params) => {
      if (method === 'Network.requestWillBeSent') requestUrls.set(params.requestId, params.request.url)
      if (method === 'Network.responseReceived' && /\.jpg(?:\?|$)/i.test(params.response.url)) {
        result.responses.push({ url: params.response.url, status: params.response.status, headers: params.response.headers })
      }
      if (method === 'Network.loadingFailed' && /\.jpg(?:\?|$)/i.test(requestUrls.get(params.requestId) || '')) {
        result.failures.push({ url: requestUrls.get(params.requestId), error: params.errorText })
      }
      if (method === 'Runtime.exceptionThrown') result.failures.push({ exception: params.exceptionDetails.text })
    })
    await debuggerAPI.sendCommand('Network.enable')
    await debuggerAPI.sendCommand('Runtime.enable')
    const evaluate = async expression => {
      const value = await debuggerAPI.sendCommand('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true })
      if (value.exceptionDetails) throw new Error(JSON.stringify(value.exceptionDetails))
      return value.result.value
    }
    let panelPolls = 0
    await until(async () => {
      const ready = await evaluate('!!(window.Shiny&&Shiny.shinyapp&&Shiny.shinyapp.isConnected()&&document.getElementById("leaflet_map-kmz_file"))')
      if (!ready && ++panelPolls % 40 === 0) {
        result.startupState = await evaluate(`({url:location.href,ready:document.readyState,
          connected:!!(window.Shiny&&Shiny.shinyapp&&Shiny.shinyapp.isConnected()),
          text:document.body?.innerText.slice(0,2500),host:document.getElementById('panel_host-panel_host')?.outerHTML.slice(0,1500)})`)
        console.log('STARTUP ' + JSON.stringify(result.startupState))
      }
      return ready
    }, 'Mapping panel did not finish rendering', 480)
    console.log('Uploading original Black Mountain KMZ through the normal file input')
    await evaluate(`(() => {const n=document.getElementById('control_form-user_name');if(n&&n.options.length)$(n).val(n.options[0].value).trigger('change');return true})()`)
    const document = await debuggerAPI.sendCommand('DOM.getDocument', { depth: 1 })
    const input = await debuggerAPI.sendCommand('DOM.querySelector', { nodeId: document.root.nodeId, selector: '#leaflet_map-kmz_file' })
    await debuggerAPI.sendCommand('DOM.setFileInputFiles', { nodeId: input.nodeId, files: [kmz] })
    const choices = await until(async () => {
      const state = await evaluate(`({images:[...(document.getElementById('pano360_image-img_dd')?.options||[])].map(n=>n.value).filter(n=>/\\.jpg$/i.test(n)),notice:document.getElementById('leaflet_map-map_notice')?.innerText,errors:[...document.querySelectorAll('.shiny-output-error')].map(n=>n.innerText)})`)
      if (state.errors.length || /ExifTool Required/.test(state.notice || '')) throw new Error(JSON.stringify(state))
      return state.images.length === 5 ? state.images : false
    }, 'The five KMZ images were not indexed', 240)
    for (const image of choices) {
      const started = Date.now()
      await evaluate(`$('#pano360_image-img_dd').val(${JSON.stringify(image)}).trigger('change');true`)
      const state = await until(async () => {
        const state = await evaluate(`(() => {const f=document.querySelector('#pano360_image-pano_iframe iframe');if(!f)return {};const w=f.contentWindow,d=f.contentDocument,e=d.querySelector('.pnlm-error-msg');return {src:f.src,loaded:!!w.viewer&&w.viewer.isLoaded(),canvas:!!d.querySelector('canvas'),error:e&&w.getComputedStyle(e).display!=='none'?e.innerText:''}})()`)
        return state.src && decodeURIComponent(state.src).includes(image) && (state.loaded || state.error) ? state : false
      }, `Panorama never loaded: ${image}`, 160)
      result.images.push({ image, elapsedMs: Date.now() - started, ...state })
      console.log(JSON.stringify(result.images.at(-1)))
      assert.equal(state.error, '')
      assert.equal(state.loaded, true)
      assert.equal(state.canvas, true)
    }
    result.session = await evaluate('({connected:Shiny.shinyapp.isConnected(),errors:[...document.querySelectorAll(".shiny-output-error")].map(n=>n.innerText)})')
    assert.equal(result.session.connected, true)
    assert.deepEqual(result.session.errors, [])
    assert.deepEqual(result.failures, [])
    assert.ok(result.responses.length >= 5)
    for (const response of result.responses) {
      assert.equal(response.status, 200)
      const cacheControl = Object.entries(response.headers).find(([key]) => key.toLowerCase() === 'cache-control')?.[1]
      assert.equal(cacheControl, 'no-store', response.url)
    }
    result.cacheSizeBytes = await session.defaultSession.getCacheSize()
    const screenshot = await win.webContents.capturePage()
    fs.writeFileSync(path.join(sourceRoot, 'dev', 'panorama-loading-viewer.png'), screenshot.resize({ width: 1280 }).toPNG())
    result.passed = true
  } catch (error) {
    result.error = error.stack || String(error)
    console.error(result.error)
  } finally {
    result.finishedAt = new Date().toISOString()
    result.serverOutput = serverOutput
    fs.writeFileSync(output, JSON.stringify(result, null, 2))
    if (win && !win.isDestroyed()) win.destroy()
    if (server && server.exitCode === null) {
      spawnSync('taskkill', ['/PID', String(server.pid), '/T', '/F'], { windowsHide: true })
      await wait(1000)
    }
    app.exit(result.passed ? 0 : 1)
  }
}

;(process.versions.electron ? nativeCheck() : orchestrate()).catch(error => { console.error(error); process.exitCode = 1 })
