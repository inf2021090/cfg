#!/usr/bin/env bash

# Die die by my hand existing polybars
killall -q polybar

# wait
while pgrep -u $UID -x polybar >/dev/null; do sleep 1; done

# start kafterbar
polybar mybar 2>&1 | tee -a /tmp/polybar.log & disown
