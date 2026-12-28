// Bump the version in manifest.json with every change to this directory, to see
// in chrome://extensions which one Chrome has read. Then reload the extension
// there: after only a browser restart, Chrome can show the new version but keep
// running the old copy of this file.

// Scripts to run, with match patterns for the pages to run them on.
// Add each script's hosts to host_permissions in manifest.json too.
const SCRIPTS = [
  {
    id: 'edx-close-popup',
    matches: ['https://learning.edx.org/*'],
    js: [{ file: 'edx-close-popup.js' }]
  },
  {
    id: 'realestateu',
    matches: ['https://*.realestateu.com/*'],
    js: [{ file: 'html2pdf.bundle.min.js' }, { file: 'realestateu.js' }]
  },
  {
    id: 'forgejo-expand',
    matches: ['http://localhost:3123/*'],
    js: [{ file: 'forgejo-expand.js' }]
  },
  {
    id: 'forgejo-single-comment',
    matches: ['http://localhost:3123/*'],
    js: [{ file: 'forgejo-single-comment.js' }]
  }
];

// Clicking the toolbar icon turns the scripts off or on for that tab. Registered
// scripts can't be limited to some tabs, so each page load runs them instead.

const offKey = (tabId) => `off-${tabId}`;

async function isOff(tabId) {
  const key = offKey(tabId);
  const stored = await chrome.storage.session.get(key);
  return key in stored;
}

async function matchingScripts(tabId) {
  const matching = [];
  for (const script of SCRIPTS) {
    const tabs = await chrome.tabs.query({ url: script.matches });
    if (tabs.some((tab) => tab.id === tabId)) {
      matching.push(script);
    }
  }
  return matching;
}

async function runScript(script, target) {
  try {
    const results = await chrome.userScripts.execute({ target, js: script.js });
    for (const { error } of results) {
      if (error) {
        console.error(`User script "${script.id}" failed: ${error}`);
      }
    }
  } catch (err) {
    let hint = '';
    if (err.message.startsWith('Could not load')) {
      hint =
        ' If it is listed in vendor.txt, run ' +
        'bin/chrome-extension-fetch-vendor.sh on this directory ' +
        '(chrome.sh does on launch), then reload the extension.';
    }
    console.error(`User script "${script.id}" not run: ${err.message.replace(/\.$/, '')}.${hint}`);
  }
}

// Evaluates to true only the first time it runs in a page.
const IS_FIRST_RUN = `(() => {
  const isFirst = !globalThis.userscriptsRan;
  globalThis.userscriptsRan = true;
  return isFirst;
})()`;

// Going back can restore a page from memory with its scripts still running.
async function isFirstRun(target) {
  const [{ result }] = await chrome.userScripts.execute({
    target,
    js: [{ code: IS_FIRST_RUN }]
  });
  return result;
}

async function onPageLoad({ tabId, frameId, documentId }) {
  if (frameId !== 0) {
    return;
  }
  const off = await isOff(tabId);
  if (off) {
    // Navigating clears a tab's badge.
    await chrome.action.setBadgeText({ tabId, text: 'off' });
    return;
  }
  const scripts = await matchingScripts(tabId);
  if (scripts.length === 0) {
    return;
  }
  if (!chrome.userScripts) {
    console.error(
      'User scripts are off. Turn on "Allow User Scripts" in this ' +
        "extension's details page, then reload the extension."
    );
    return;
  }
  const target = { tabId, documentIds: [documentId] };
  const firstRun = await isFirstRun(target);
  if (!firstRun) {
    return;
  }
  await Promise.all(scripts.map((script) => runScript(script, target)));
}

async function toggleTab({ id: tabId }) {
  const wasOff = await isOff(tabId);
  if (wasOff) {
    await chrome.storage.session.remove(offKey(tabId));
  } else {
    await chrome.storage.session.set({ [offKey(tabId)]: true });
  }
  await chrome.action.setBadgeText({ tabId, text: wasOff ? '' : 'off' });
  // A script that already ran can't be undone without reloading the page.
  const scripts = await matchingScripts(tabId);
  if (scripts.length > 0) {
    await chrome.tabs.reload(tabId);
  }
}

// Earlier versions registered the scripts, which would ignore the toggle.
async function clearRegistered() {
  if (!chrome.userScripts) {
    console.warn('Registered user scripts not cleared: user scripts are off.');
    return;
  }
  await chrome.userScripts.unregister();
}

chrome.runtime.onInstalled.addListener(clearRegistered);
chrome.webNavigation.onCommitted.addListener(onPageLoad);
chrome.action.onClicked.addListener(toggleTab);
chrome.tabs.onRemoved.addListener((tabId) =>
  chrome.storage.session.remove(offKey(tabId))
);
