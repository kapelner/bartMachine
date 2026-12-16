#!/bin/bash
# blocks while the 1-minute load average is above 16
while awk '{exit !($1 > 16)}' /proc/loadavg; do sleep 60; done
