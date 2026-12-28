import { StrictMode } from "react";
import { createRoot } from "react-dom/client";
import { App } from "./App";
import "./styles.css";

// Clickjacking guard. `frame-ancestors` is ignored in a <meta> CSP and GitHub
// Pages sends no headers, so the app refuses to start inside a frame.
if (window.top !== window.self) {
  throw new Error("This app does not run inside a frame.");
}

createRoot(document.getElementById("root")!).render(
  <StrictMode>
    <App />
  </StrictMode>,
);
