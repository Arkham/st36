import "@fontsource-variable/jost";
import "@fontsource-variable/noto-sans-display";
import "@fontsource/ibm-plex-mono/400.css";
import "./style.css";
import "./inspection.css";
import "./exploded.css";
import "./overlay.css";
import "./bench.css";
import "./dynamics.css";
import "./crown.css";
import "./chrome.css";
import "./inspection-cad.css";
import "./study.css";
import {
  Download,
  createElement,
  ArrowLeft,
  ArrowRight,
  Blend,
  Boxes,
  Orbit,
  Disc3,
  Cog,
  GitFork,
  Aperture,
  Layers,
  SlidersHorizontal,
  EyeOff,
  Eye,
  RotateCcw,
  X,
  Scan,
  Info,
  Pause,
  Play,
  StepForward,
  Menu,
  Box,
  Plus,
  Minus,
  FlipVertical2,
  Minimize,
  Maximize,
  Move3d,
  Mouse,
  Volume2,
  VolumeX,
  Watch,
  CircleDot,
} from "lucide";
const icons = {
  ArrowLeft,
  ArrowRight,
  Download,
  Blend,
  Boxes,
  CircleDot,
  Orbit,
  Disc3,
  Cog,
  GitFork,
  Aperture,
  Layers,
  SlidersHorizontal,
  EyeOff,
  Eye,
  RotateCcw,
  X,
  Scan,
  Info,
  Pause,
  Play,
  StepForward,
  Menu,
  Box,
  Plus,
  Minus,
  FlipVertical2,
  Minimize,
  Maximize,
  Move3d,
  Mouse,
  Volume2,
  VolumeX,
  Watch,
  // Two wheels in mesh, drawn on Lucide's 24-unit grid.
  GearPair: [
    ["circle", { cx: 8.5, cy: 12, r: 6.5 }],
    ["circle", { cx: 18.5, cy: 12, r: 3.5 }],
  ],
};
customElements.define(
  "ui-icon",
  class extends HTMLElement {
    static observedAttributes = ["name"];
    attributeChangedCallback(_, old, n) {
      this.replaceChildren(createElement(icons[n]));
    }
  },
);
