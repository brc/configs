# KWin RA24 regression workaround (Dec 2026, Plasma 6.8 + amdgpu DCE 11.2 / RX 570):
# on the first Plasma start after boot, KWin requests an RGBA8888 ("RA24")
# hardware cursor plane that amdgpu rejects, so every atomic modeset fails
# (~24s hang, then a corrupt/rotated fallback). Draw the cursor in software.
export KWIN_FORCE_SW_CURSOR=1
