#!/bin/bash
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
# metalprep.sh: prepare an EC2 metal host (Debian 12) for as.sh.  Our own instance only.
set -u
export DEBIAN_FRONTEND=noninteractive
sudo systemctl stop unattended-upgrades apt-daily.timer apt-daily-upgrade.timer 2>/dev/null
sudo apt-get update -q > ~/apt.log 2>&1
sudo apt-get install -y -q build-essential git xfsprogs numactl linux-perf linux-cpupower gdb fio > ~/apt2.log 2>&1
root=$(lsblk -no PKNAME "$(findmnt -no SOURCE /)")
n=0
for d in $(lsblk -dno NAME,TYPE | awk '$2=="disk"{print $1}' | grep nvme | grep -v "^$root$"); do
	n=$((n + 1)); m=/data$n
	sudo mkfs.xfs -q -f /dev/$d && sudo mkdir -p $m && sudo mount -o noatime /dev/$d $m && sudo chown admin $m
done
for g in /sys/devices/system/cpu/cpu*/cpufreq/scaling_governor; do echo performance | sudo tee $g > /dev/null 2>&1; done
echo 1 | sudo tee /sys/devices/system/cpu/intel_pstate/no_turbo > /dev/null 2>&1
echo off | sudo tee /sys/devices/system/cpu/smt/control > /dev/null 2>&1
echo madvise | sudo tee /sys/kernel/mm/transparent_hugepage/enabled > /dev/null
sudo sysctl -q vm.swappiness=1 kernel.numa_balancing=0 kernel.perf_event_paranoid=-1 kernel.kptr_restrict=0
{ lscpu | grep -E 'Model name|Socket|NUMA|^CPU\(s\)|On-line|L3'; free -g | sed -n 2p; df -h | grep data
  for i in /sys/class/nvme/nvme*; do echo "$i node $(cat $i/device/numa_node 2>/dev/null)"; done
  echo "gov=$(cat /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor 2>/dev/null) no_turbo=$(cat /sys/devices/system/cpu/intel_pstate/no_turbo 2>/dev/null) smt=$(cat /sys/devices/system/cpu/smt/control)"
  perf stat -e cycles true 2>&1 | grep cycles; numactl -H | grep -A3 distances; } > ~/metal.txt 2>&1
echo METALPREP END
