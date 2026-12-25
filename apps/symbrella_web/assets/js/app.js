// apps/symbrella_web/assets/js/app.js

import "phoenix_html"
import { Socket } from "phoenix"
import { LiveSocket } from "phoenix_live_view"
import topbar from "../vendor/topbar"

// Import ChatInput from dedicated hooks file (Option B)
import { ChatInput } from "./hooks/chat"

const Hooks = {}
Hooks.ChatInput = ChatInput

// One bounded same-origin request at a time. No direct phone connection.
Hooks.CameraPreview = {
  mounted() {
    this.image = this.el.querySelector("#chat-camera-image")
    this.status = this.el.querySelector("#chat-camera-status")
    this.active = true
    this.refresh = async () => {
      if (!this.active) return
      if (document.hidden) {
        this.clearFrame("Waiting for camera…")
        this.timer = setTimeout(this.refresh, 1000)
        return
      }
      this.request = new AbortController()
      const timeout = setTimeout(() => this.request.abort(), 3000)
      try {
        const response = await fetch("/camera/preview.jpg", {
          cache: "no-store", credentials: "same-origin", signal: this.request.signal
        })
        if (!response.ok || !response.headers.get("content-type")?.startsWith("image/jpeg")) {
          this.clearFrame(response.status === 401 || response.status === 403 ? "Camera access unavailable" : "Waiting for camera…")
        } else {
          const blob = await response.blob()
          if (this.active) {
            const previous = this.frameUrl
            this.frameUrl = URL.createObjectURL(blob)
            this.image.src = this.frameUrl
            this.image.classList.remove("hidden")
            this.status.classList.add("hidden")
            if (previous) URL.revokeObjectURL(previous)
          }
        }
      } catch (_) {
        if (this.active) this.clearFrame("Waiting for camera…")
      } finally {
        clearTimeout(timeout)
        if (this.active) this.timer = setTimeout(this.refresh, 200)
      }
    }
    this.refresh()
  },
  clearFrame(message) {
    this.image.removeAttribute("src")
    this.image.classList.add("hidden")
    this.status.textContent = message
    this.status.classList.remove("hidden")
    if (this.frameUrl) URL.revokeObjectURL(this.frameUrl)
    this.frameUrl = null
  },
  destroyed() {
    this.active = false
    clearTimeout(this.timer)
    this.request?.abort()
    this.clearFrame("Waiting for camera…")
  }
}

// The server owns the phase clock. Browser audio and rendering are best effort.
Hooks.SensoryExperiment = {
  mounted() {
    this.lastCue = this.el.dataset.cue
    this.onClick = (event) => {
      if (event.target.closest("#experiment-start, #experiment-resume")) {
        const Audio = window.AudioContext || window.webkitAudioContext
        if (Audio) {
          try {
            this.audio ||= new Audio()
            this.audio.resume().catch(() => {})
          } catch (_) {}
        }
      }
      if (event.target.closest("[data-experiment-download]")) {
        const data = this.el.querySelector("#experiment-export-data")
        if (!data) return
        const url = URL.createObjectURL(new Blob([data.textContent], {type: "application/json"}))
        const link = document.createElement("a")
        link.href = url
        link.download = "symbrella-experiment.json"
        link.click()
        setTimeout(() => URL.revokeObjectURL(url), 1000)
      }
    }
    this.onVisibility = () => {
      if (!document.hidden) this.pushEvent("experiment-sync", {})
    }
    this.el.addEventListener("click", this.onClick)
    document.addEventListener("visibilitychange", this.onVisibility)
  },
  updated() {
    const cue = this.el.dataset.cue
    if (cue === this.lastCue) return
    this.lastCue = cue
    if (document.hidden || this.audio?.state !== "running") return
    if (!/:(preparing|measuring|completed|aborted)$/.test(cue)) return
    const oscillator = this.audio.createOscillator()
    const gain = this.audio.createGain()
    oscillator.frequency.value = cue.endsWith(":measuring") ? 880 : 440
    gain.gain.value = 0.08
    oscillator.connect(gain).connect(this.audio.destination)
    oscillator.start()
    oscillator.stop(this.audio.currentTime + 0.22)
    oscillator.onended = () => { oscillator.disconnect(); gain.disconnect() }
  },
  reconnected() { this.pushEvent("experiment-sync", {}) },
  destroyed() {
    this.el.removeEventListener("click", this.onClick)
    document.removeEventListener("visibilitychange", this.onVisibility)
    this.audio?.close().catch(() => {})
  }
}

const setTheme = (theme) => {
  if (theme === "system") {
    localStorage.removeItem("phx:theme")
    document.documentElement.removeAttribute("data-theme")
  } else {
    localStorage.setItem("phx:theme", theme)
    document.documentElement.setAttribute("data-theme", theme)
  }
}

if (!document.documentElement.hasAttribute("data-theme")) {
  setTheme(localStorage.getItem("phx:theme") || "system")
}

window.addEventListener("storage", (event) => {
  if (event.key === "phx:theme") setTheme(event.newValue || "system")
})

window.addEventListener("phx:set-theme", (event) => {
  setTheme(event.target.dataset.phxTheme)
})

/* ──────────────────────────────── Utilities ──────────────────────────────── */

const isEditableTarget = (el) =>
  el && (el.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(el.tagName))

const isPrintable = (e) =>
  e.key && e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey

/* ───────────────── ScrollOnEvent (replaces AutoScroll) ──────────────────── */
/* Only scrolls when LiveView pushes "chat:scroll". Does one initial scroll
   on mount without animation; no auto-scroll on every DOM patch. */
Hooks.ScrollOnEvent = {
  mounted() {
    const scrollMessagesBottom = (smooth = true) => {
      const bottom = this.el.querySelector("#bottom")
      if (bottom) {
        bottom.scrollIntoView({ behavior: smooth ? "smooth" : "auto", block: "end" })
      } else {
        this.el.scrollTo({ top: this.el.scrollHeight, behavior: smooth ? "smooth" : "auto" })
      }
    }

    const scrollComposerIntoView = (smooth = true) => {
      const composer = document.getElementById("chat-composer")
      if (composer) {
        composer.scrollIntoView({ behavior: smooth ? "smooth" : "auto", block: "end" })
      }
      const doc = document.scrollingElement || document.documentElement
      window.scrollTo({ top: doc.scrollHeight, behavior: smooth ? "smooth" : "auto" })
      const input = document.getElementById("chat-input")
      if (input && !input.disabled) {
        setTimeout(() => input.focus({ preventScroll: true }), 50)
      }
    }

    // initial scroll after mount & patch settle
    requestAnimationFrame(() => requestAnimationFrame(() => scrollMessagesBottom(false)))

    this.handleEvent("chat:scroll", (payload = {}) => {
      const to = payload.to || "messages"
      if (to === "composer") {
        scrollMessagesBottom(true)
        scrollComposerIntoView(true)
      } else {
        scrollMessagesBottom(true)
      }
    })
  }
}

// Diagnostic clipboard controls use the standalone brain_report_copy.js asset.

/* ───────────────────── CSS size vars for header/footer ──────────────────── */
function makeSizer(varName, fallbackPx) {
  return {
    mounted() {
      const root = document.documentElement
      this.apply = () => {
        const h = this.el?.getBoundingClientRect().height || fallbackPx
        root.style.setProperty(varName, `${h}px`)
      }
      this._ro = new ResizeObserver(this.apply)
      this._ro.observe(this.el)
      window.addEventListener("resize", this.apply)
      this.apply()
    },
    destroyed() {
      this._ro?.disconnect()
      window.removeEventListener("resize", this.apply)
    }
  }
}

Hooks.HeaderSizer   = makeSizer("--hdr", 56)
Hooks.FooterSizer   = makeSizer("--ftr", 72)
Hooks.ComposerSizer = makeSizer("--composer-h", 72)

/* ───────────── BrainMap (SVG click/keyboard interactivity) ─────────────── */
/*
Usage:
  - Wrap your inline SVG:
      <div id="brain-map" phx-hook="BrainMap"> ...inline SVG here... </div>
  - Mark elements with data-region="lifg|ofc|hippocampus|..." when possible.
  - If data-region is absent, fallback to inkscape:label or id from nearest <g>.
Events pushed:
  - "select-region", payload: {region: "<key>"}
  - "hover-region",  payload: {region: "<key>", on: true|false}
*/
Hooks.BrainMap = {
  mounted() {
    this._handlers = []
    this.scan()
  },
  updated() {
    // SVG can be re-patched; re-scan and re-bind listeners
    this.unbindAll()
    this.scan()
  },
  destroyed() {
    this.unbindAll()
  },

  scan() {
    this.svg = this.el.querySelector("svg")
    if (!this.svg) return

    // Make the SVG keyboard-focusable
    this.svg.setAttribute("tabindex", "0")
    this.svg.setAttribute("role", "application")

    // Candidates:
    const candidates = Array.from(
      this.svg.querySelectorAll("[data-region], g[inkscape\\:label], g[id], path[id]")
    )

    // Deduplicate by element identity
    const seen = new Set()
    const pick = []
    for (const el of candidates) {
      const key = this.regionKey(el)
      if (!key || seen.has(el)) continue
      seen.add(el)
      pick.push({ el, key })
    }

    // Bind events
    pick.forEach(({ el, key }) => {
      // Visual affordances
      el.style.cursor = "pointer"
      el.setAttribute("tabindex", "0")
      el.setAttribute("role", "button")
      el.setAttribute("aria-label", `Select region ${key}`)

      const onClick = (e) => {
        e.preventDefault()
        this.highlight(el)
        this.pushEvent("select-region", { region: key })
      }
      const onKey = (e) => {
        if (e.key === "Enter" || e.key === " ") {
          e.preventDefault() // prevent scroll/activation outside the SVG
          this.highlight(el)
          this.pushEvent("select-region", { region: key })
        }
      }
      const onEnter = () => {
        el.dataset._hover = "1"
        this.pushEvent("hover-region", { region: key, on: true })
      }
      const onLeave = () => {
        delete el.dataset._hover
        this.pushEvent("hover-region", { region: key, on: false })
      }

      el.addEventListener("click", onClick)
      el.addEventListener("keydown", onKey)
      el.addEventListener("mouseenter", onEnter)
      el.addEventListener("mouseleave", onLeave)
      this._handlers.push(
        [el, "click", onClick],
        [el, "keydown", onKey],
        [el, "mouseenter", onEnter],
        [el, "mouseleave", onLeave]
      )
    })
  },

  unbindAll() {
    (this._handlers || []).forEach(([el, evt, fn]) => {
      try { el.removeEventListener(evt, fn) } catch(_) {}
    })
    this._handlers = []
  },

  regionKey(el) {
    // 1) explicit data-region takes precedence
    const explicit = el.getAttribute?.("data-region")
    if (explicit) return this.normalize(explicit)

    // 2) walk up to a <g> that has an inkscape:label or id
    let node = el
    while (node && node !== this.svg) {
      if (node.getAttribute) {
        const lab = node.getAttribute("inkscape:label") || node.getAttribute("label")
        if (lab) return this.normalize(lab)
        const id  = node.id
        if (id) return this.normalize(id)
      }
      node = node.parentNode
    }
    return null
  },

  normalize(s) {
    const k = String(s).trim().toLowerCase().replace(/\s+/g, "_").replace(/[^\w]/g, "_")
    // Map common labels from the provided SVG (e.g., "Cerebrellum" typo) to app keys
    const aliases = {
      cerebrellum: "cerebellum",
      cerebellum: "cerebellum",
      cortex: "frontal", // generic fallback
      eyes: "temporal",
      pons: "thalamus",
      lifg: "lifg",
      ofc: "ofc",
      hippocampus: "hippocampus",
      pmtg: "pmtg",
      temporal: "temporal",
      frontal: "frontal",
      thalamus: "thalamus"
    }
    return aliases[k] || k
  },

  highlight(el) {
    // Lightweight highlight: add a transient outline
    el.dataset._selected = "1"
    const prev = el.style.filter
    el.style.filter = "drop-shadow(0 0 6px rgba(16,185,129,0.85))"
    setTimeout(() => {
      if (!el.dataset._hover) {
        delete el.dataset._selected
        el.style.filter = prev || ""
      }
    }, 450)
  }
}

/* ───────── (Optional) Minimal live workspace feed hook (auto-trim/scroll) ─ */
Hooks.WorkspaceFeed = {
  mounted() {
    this.max = parseInt(this.el.dataset.max || "200", 10)
    this.autoscroll = this.el.dataset.autoscroll === "1"
  },
  updated() {
    // Trim children if they grow too many
    if (this.max && this.el.children.length > this.max) {
      const excess = this.el.children.length - this.max
      for (let i = 0; i < excess; i++) this.el.removeChild(this.el.firstElementChild)
    }
    if (this.autoscroll) {
      this.el.scrollTop = this.el.scrollHeight
    }
  }
}

/* ─────────────────────────── LiveSocket bootstrap ────────────────────────── */
let csrfToken = document.querySelector("meta[name='csrf-token']")?.getAttribute("content")
let liveSocket = new LiveSocket("/live", Socket, { hooks: Hooks, params: { _csrf_token: csrfToken } })

topbar.config({ barThickness: 3, barColors: { 0: "#10b981" }, shadowColor: "rgba(0,0,0,0.3)" })
window.addEventListener("phx:page-loading-start", () => topbar.show())
window.addEventListener("phx:page-loading-stop", () => topbar.hide())

// --- Global fallback: focus chat on first printable key and insert the char ---
;(function () {
  const isEditableTarget = (el) =>
    el && (el.isContentEditable || ["INPUT","TEXTAREA","SELECT"].includes(el.tagName))

  const isPrintable = (e) =>
    e.key && e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey

  // Capture=true so we run before random handlers that might preventDefault
  window.addEventListener(
    "keydown",
    (e) => {
      if (!isPrintable(e)) return
      if (isEditableTarget(e.target)) return

      const chat = document.querySelector("#chat-input, textarea[data-role='chat']")
      if (!chat || chat.disabled) return

      // Prevent page hotkeys, focus chat, and insert the key you typed.
      e.preventDefault()
      const pos = chat.selectionStart ?? chat.value.length
      const ch = e.key
      chat.focus({ preventScroll: true })
      // Insert on the next frame so selection is stable after focus()
      requestAnimationFrame(() => {
        chat.setRangeText(ch, pos, pos, "end")
        chat.dispatchEvent(new Event("input", { bubbles: true }))
      })
    },
    { capture: true }
  )
})()

liveSocket.connect()
window.liveSocket = liveSocket
