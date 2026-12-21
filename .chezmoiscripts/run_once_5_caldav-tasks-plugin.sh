#!/bin/bash

# Gatekeeper: only machines with mangowc + a noctalia setup get the CalDAV
# tasks plugin. Everything else skips silently so `cz apply` never blocks.
if command -v mango >/dev/null 2>&1 && [ -f "$HOME/.config/noctalia/config.toml" ]; then
    echo "🔌 Mango + noctalia detected on $(hostname) — installing CalDAV tasks plugin."

    # 1. Register the plugin source (idempotent: check the list first).
    if noctalia msg plugins source list 2>/dev/null | grep -q "^caldav-tasks "; then
        echo "   caldav-tasks source already registered — skipping."
    else
        noctalia msg plugins source add caldav-tasks git https://github.com/janesser/noctalia-caldav-tasks \
            || echo "⚠️  plugin source add failed — run by hand:" \
               "     noctalia msg plugins source add caldav-tasks git https://github.com/janesser/noctalia-caldav-tasks"
    fi

    # 2. Enable the plugin (idempotent). Settings come from chezmoi dotfiles.
    if noctalia msg plugins list 2>/dev/null | grep -q "tomassplatch/caldav-tasks .* enabled"; then
        echo "   plugin already enabled — skipping."
    else
        noctalia msg plugins enable tomassplatch/caldav-tasks \
            || echo "⚠️  plugin enable failed — run by hand:" \
               "     noctalia msg plugins enable tomassplatch/caldav-tasks"
    fi
else
    echo "⏭️  No mangowc + noctalia setup on $(hostname) — skipping CalDAV tasks plugin."
fi

exit 0
