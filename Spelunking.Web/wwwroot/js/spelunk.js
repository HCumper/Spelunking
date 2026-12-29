(function () {
  const handledKeys = new Set([
    "ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight",
    "Up", "Down", "Left", "Right",
    "w", "a", "s", "d", "l", "f", "i", "t", "q",
    "F5", "F9", " ", "Escape", "Enter", "Backspace",
    "Home", "PageUp", "End", "PageDown", "Clear"
  ]);

  const movementKeys = new Set([
    "ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight",
    "Up", "Down", "Left", "Right",
    "w", "a", "s", "d",
    "Home", "PageUp", "End", "PageDown"
  ]);

  let viewportObserver;
  let audioContext;
  let audioReady = Promise.resolve();

  function enableCombatAudio() {
    if (!window.AudioContext) return;

    audioContext ??= new AudioContext();
    if (audioContext.state === "suspended") {
      audioReady = audioContext.resume().catch(function () {});
    }
  }

  function playCombatSound(kill) {
    return audioReady.then(function () {
      if (audioContext?.state !== "running") return;

      const oscillator = audioContext.createOscillator();
      const gain = audioContext.createGain();
      const start = audioContext.currentTime;
      const end = start + (kill ? 0.13 : 0.075);
      oscillator.frequency.setValueAtTime(kill ? 160 : 270, start);
      oscillator.frequency.exponentialRampToValueAtTime(kill ? 62 : 110, end);
      gain.gain.setValueAtTime(0.001, start);
      gain.gain.linearRampToValueAtTime(0.13, start + 0.004);
      gain.gain.exponentialRampToValueAtTime(0.001, end);
      oscillator.connect(gain).connect(audioContext.destination);
      oscillator.start(start);
      oscillator.stop(end);
      oscillator.onended = function () {
        oscillator.disconnect();
        gain.disconnect();
      };
    });
  }

  function focusGame() {
    window.setTimeout(function () {
      const shell = document.querySelector(".spelunk-shell");
      if (shell) {
        shell.focus();
      }
    }, 0);
  }

  function handlePointerDown(event) {
    if (event.isTrusted) enableCombatAudio();
    if (!(event.target instanceof Element && event.target.closest("button"))) focusGame();
  }

  function handleKeyDown(event) {
    // Leave browser and system shortcuts such as Ctrl+F alone.
    if (event.ctrlKey || event.altKey || event.metaKey) return;

    const key = event.key;
    const normalized = key && key.length === 1 ? key.toLowerCase() : key;
    const isDigit = normalized >= "0" && normalized <= "9";
    const isNumpadDigit = isDigit && event.code === "Numpad" + normalized;
    const isMovement = movementKeys.has(key) || movementKeys.has(normalized)
      || (isNumpadDigit && normalized !== "0" && normalized !== "5");

    if (!handledKeys.has(key) && !handledKeys.has(normalized) && !isDigit) {
      return;
    }

    if (event.isTrusted) enableCombatAudio();
    if (event.target instanceof HTMLButtonElement && (key === "Enter" || key === " ")) return;

    event.preventDefault();

    if (window.spelunk.keyboardReceiver) {
      const name = isNumpadDigit ? event.code : normalized;
      const keyToSend = (event.repeat && isMovement) ? "run:" + name : name;
      window.spelunk.keyboardReceiver.invokeMethodAsync("HandleKeyDown", keyToSend)
        .catch(function (error) { console.error("spelunk key dispatch failed", error); });
    }
  }

  function installKeyboard() {
    if (window.__spelunkPointerHandler) {
      document.removeEventListener("pointerdown", window.__spelunkPointerHandler, true);
    }

    if (window.__spelunkKeyHandler) {
      document.removeEventListener("keydown", window.__spelunkKeyHandler, true);
    }

    window.__spelunkPointerHandler = handlePointerDown;
    window.__spelunkKeyHandler = handleKeyDown;

    document.addEventListener("pointerdown", window.__spelunkPointerHandler, true);
    document.addEventListener("keydown", window.__spelunkKeyHandler, true);
  }

  function observeViewport(receiver) {
    viewportObserver?.disconnect();
    const frame = document.querySelector(".map-wrap");
    if (!frame) {
      return;
    }

    let previousColumns;
    let previousRows;

    viewportObserver = new ResizeObserver(function ([entry]) {
      const style = getComputedStyle(frame);
      const tileSize = parseFloat(style.getPropertyValue("--tile-size"));
      const padding = 2 * parseFloat(style.getPropertyValue("--map-padding"));
      const columns = Math.max(1, Math.floor((entry.contentRect.width - padding) / tileSize));
      const rows = Math.max(1, Math.floor((entry.contentRect.height - padding) / tileSize));

      if (columns === previousColumns && rows === previousRows) {
        return;
      }

      previousColumns = columns;
      previousRows = rows;
      receiver.invokeMethodAsync("HandleViewportResize", columns, rows)
        .catch(function (error) { console.error("spelunk viewport resize failed", error); });
    });
    viewportObserver.observe(frame);
  }

  function disconnect() {
    viewportObserver?.disconnect();
    document.removeEventListener("pointerdown", window.__spelunkPointerHandler, true);
    document.removeEventListener("keydown", window.__spelunkKeyHandler, true);
    window.spelunk.keyboardReceiver = null;
  }

  window.spelunk = {
    keyboardReceiver: window.spelunk && window.spelunk.keyboardReceiver || null,
    setKeyboardReceiver: function (receiver) {
      window.spelunk.keyboardReceiver = receiver;
      installKeyboard();
      observeViewport(receiver);
    },
    disconnect: disconnect,
    playCombatSound: playCombatSound,
    focusGame: focusGame
  };

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", installKeyboard, { once: true });
  } else {
    installKeyboard();
  }
}());
