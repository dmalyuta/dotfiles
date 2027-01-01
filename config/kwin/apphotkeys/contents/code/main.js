// Hotkeys that focus an app, or launch it if it has no window.
//
// Focusing picks the app's best window across all virtual desktops, switching desktop and
// un-minimizing as needed. Launching invokes kglobalaccel's "_launch" action of the app's desktop
// entry, so the app starts just like from the app menu. That action only exists once the entry is
// registered with kglobalaccel, which provision does (scripts/configure_kde).
//
// The keys here are defaults: provision sets the same ones, and they can be changed in System
// Settings > Keyboard > Shortcuts > KWin.

// Desktop entry to launch, and the ids that identify the app's windows (lowercase resource class,
// resource name or desktop file name).
const apps = {
    brave: { desktop: "brave-browser.desktop", ids: ["brave-browser"] },
    kitty: { desktop: "kitty.desktop", ids: ["kitty"] },
    dolphin: { desktop: "org.kde.dolphin.desktop", ids: ["org.kde.dolphin"] },
    fsearch: { desktop: "io.github.cboxdoerfer.FSearch.desktop", ids: ["io.github.cboxdoerfer.fsearch"] },
    pureref: { desktop: "pureref.desktop", ids: ["pureref"] },
    obsidian: { desktop: "md.obsidian.Obsidian.desktop", ids: ["md.obsidian.obsidian"] },
    inkscape: { desktop: "org.inkscape.Inkscape.desktop", ids: ["org.inkscape.inkscape"] },
    speedcrunch: { desktop: "org.speedcrunch.SpeedCrunch.desktop", ids: ["org.speedcrunch.speedcrunch"] },
    pdfxchange: { desktop: "pdf-xchange-editor.desktop", ids: ["pxceditor.exe"] },
    sumatra: { desktop: "sumatra-pdf.desktop", ids: ["sumatrapdf.exe"] },
    flameshot: { desktop: "org.flameshot.Flameshot.desktop", ids: ["flameshot"] },
    vscode: { desktop: "com.microsoft.VSCode.desktop", ids: ["com.microsoft.vscode"] },
};

// VS Code workspaces for the Meta+C, Meta+<key> sequence. provision keeps the list and passes
// it in the script's config as "<key>=<folder path>;...". It also writes the desktop entry that
// opens each folder. A workspace's window is found by the folder name in its title.
const vscodeWorkspaces = String(readConfig("vscodeWorkspaces", "")).split(";").filter(s => s)
    .map(entry => {
        const split = entry.indexOf("=");
        const key = entry.slice(0, split);
        return {
            key: key,
            folder: entry.slice(split + 1).split("/").pop(),
            desktop: "vscode-workspace-" + key.toLowerCase() + ".desktop",
        };
    });

function callKGlobalAccel(component, action) {
    // kglobalaccel's object path is the component name with non-alphanumerics turned into "_".
    const path = "/component/" + component.replace(/[^A-Za-z0-9]/g, "_");
    callDBus("org.kde.kglobalaccel", path, "org.kde.kglobalaccel.Component", "invokeShortcut",
        action);
}

function launch(app) {
    callKGlobalAccel(app.desktop, "_launch");
}

function isOnCurrentDesktop(window) {
    const current = workspace.currentDesktop;
    return window.onAllDesktops || window.desktops.some(d => d.id === current.id);
}

function matchesApp(window, app) {
    if (!window || !window.normalWindow || window.skipTaskbar) {
        return false;
    }
    const ids = [window.resourceClass, window.resourceName, window.desktopFileName]
        .map(s => String(s || "").toLowerCase());
    return app.ids.some(id => ids.includes(id));
}

// The app's best window, or null: one on the current desktop beats one elsewhere, and a shown one
// beats a minimized one. Ties go to the topmost, i.e. most recently used, window.
function findWindow(app, captionPattern) {
    let best = null;
    let bestScore = -1;
    const windows = workspace.stackingOrder;
    for (let i = windows.length - 1; i >= 0; i--) {
        const w = windows[i];
        if (!matchesApp(w, app)) {
            continue;
        }
        if (captionPattern && !captionPattern.test(w.caption)) {
            continue;
        }
        const score = (isOnCurrentDesktop(w) ? 2 : 0) + (w.minimized ? 0 : 1);
        if (score > bestScore) {
            best = w;
            bestScore = score;
        }
    }
    return best;
}

function activate(window) {
    if (!isOnCurrentDesktop(window)) {
        workspace.currentDesktop = window.desktops[0];
    }
    window.minimized = false;
    workspace.activeWindow = window;
}

function focusOrLaunch(app, captionPattern) {
    const window = findWindow(app, captionPattern);
    if (window) {
        activate(window);
    } else {
        launch(app);
    }
}

// Pressing an app's hotkey focuses it right away (or launches it). Pressing the same hotkey again
// within sequenceMs shows an overview of all of that app's windows (ExposeClass). For VS Code,
// Meta+C followed by Meta+<key> within sequenceMs focuses that workspace's window instead.
const sequenceMs = 1000;
let lastApp = null;
let lastPressedAt = 0;

function takeSequence(app) {
    const active = lastApp === app && Date.now() - lastPressedAt < sequenceMs;
    if (active) {
        lastApp = null;
        lastPressedAt = 0;
    }
    return active;
}

function focusOrExpose(app) {
    if (takeSequence(app) && matchesApp(workspace.activeWindow, app)) {
        callKGlobalAccel("kwin", "ExposeClass");
        return;
    }
    lastApp = app;
    lastPressedAt = Date.now();
    focusOrLaunch(app);
}

function hotkey(name, keys, callback) {
    registerShortcut("App Hotkeys: " + name, "App Hotkeys: " + name, keys, callback);
}

hotkey("Brave", "Meta+B", () => focusOrExpose(apps.brave));
hotkey("New Brave window", "Meta+Shift+B", () => launch(apps.brave));
hotkey("Terminal", "Meta+W", () => focusOrExpose(apps.kitty));
hotkey("New terminal", "Meta+Shift+W", () => launch(apps.kitty));
hotkey("Dolphin", "Meta+E", () => focusOrExpose(apps.dolphin));
hotkey("New Dolphin window", "Meta+Shift+E", () => launch(apps.dolphin));
hotkey("FSearch", "Meta+S", () => focusOrExpose(apps.fsearch));
hotkey("PureRef", "Meta+R", () => focusOrExpose(apps.pureref));
hotkey("Obsidian", "Meta+O", () => focusOrExpose(apps.obsidian));
hotkey("Inkscape", "Meta+I", () => focusOrExpose(apps.inkscape));
hotkey("SpeedCrunch", "Meta+N", () => focusOrExpose(apps.speedcrunch));
hotkey("PDF-XChange Editor", "Meta+P", () => focusOrExpose(apps.pdfxchange));
hotkey("SumatraPDF", "Meta+Shift+P", () => focusOrExpose(apps.sumatra));
hotkey("VS Code", "Meta+C", () => focusOrExpose(apps.vscode));

// Bring a Wine app to the front, with no key: its launcher (bin/pdf-xchange-editor,
// bin/sumatra-pdf) invokes it through kglobalaccel when it opens a file, since the app can't raise
// itself. Opening a file in a running one otherwise leaves its window in the background, with the
// launch feedback bouncing until it times out. If the app is still starting, its window is raised
// when it shows up, within raiseWaitMs.
const raiseWaitMs = 30000;

function raisable(name, app) {
    let raiseUntil = 0;
    workspace.windowAdded.connect(window => {
        if (Date.now() < raiseUntil && window.normalWindow && !window.skipTaskbar &&
            app.ids.includes(window.resourceClass.toLowerCase())) {
            raiseUntil = 0;
            activate(window);
        }
    });
    hotkey("Raise " + name, "", () => {
        const window = findWindow(app);
        if (window) {
            activate(window);
        } else {
            raiseUntil = Date.now() + raiseWaitMs;
        }
    });
}

raisable("PDF-XChange Editor", apps.pdfxchange);
raisable("SumatraPDF", apps.sumatra);

// While one of these apps has the focus, keep the NVIDIA GPU's memory clock up, by running the
// user unit nvidia-memory-awake.service: the GPU otherwise stalls for a moment when it wakes from
// idle, and the app stutters, like PDF-XChange Editor at the start of panning a page. Flameshot's
// capture window is here for the start of a drag: Xwayland draws each of its frames on the GPU,
// and KWin waits for that to finish, so at an idle clock the selection stood still for up to
// 200 ms while the cursor moved on. The window has the focus from when it shows, well before the
// drag. Only the desktop has the unit (see nvidia_memory_clock_on_focus in
// scripts/lib/hardware/system.sh); elsewhere the calls do nothing.
const gpuAwakeApps = [apps.pdfxchange, apps.flameshot];
let gpuAwake = false;

function setGpuAwake(window) {
    const ids = window ? [window.resourceClass, window.resourceName].map(s => String(s).toLowerCase()) : [];
    const awake = gpuAwakeApps.some(app => app.ids.some(id => ids.includes(id)));
    if (awake !== gpuAwake) {
        gpuAwake = awake;
        callDBus("org.freedesktop.systemd1", "/org/freedesktop/systemd1", "org.freedesktop.systemd1.Manager",
            awake ? "StartUnit" : "StopUnit", "nvidia-memory-awake.service", "replace");
    }
}

workspace.windowActivated.connect(setGpuAwake);
setGpuAwake(workspace.activeWindow);

// Notify refresh_stats (collector.py) when a window is activated, so an Alt+Tab switch where Alt
// is held stays marked until Alt is released and the chosen window gets focus.
workspace.windowActivated.connect(() => {
    callDBus("org.danymal.RefreshStats", "/RefreshStats", "org.danymal.RefreshStats",
        "WindowActivated");
});

for (const workspaceInfo of vscodeWorkspaces) {
    const app = { desktop: workspaceInfo.desktop, ids: apps.vscode.ids };
    // Titles look like "file.py - WorkspaceTitle - Visual Studio Code".
    const folder = workspaceInfo.folder.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
    const title = new RegExp("(^| - )" + folder + "( - |$)");
    // Named by the letter, which provision relies on to drop the shortcuts of removed ones.
    registerShortcut("App Hotkeys: VS Code workspace " + workspaceInfo.key,
        "App Hotkeys: VS Code " + workspaceInfo.folder, "Meta+" + workspaceInfo.key, () => {
            if (takeSequence(apps.vscode)) {
                focusOrLaunch(app, title);
            }
        });
}
