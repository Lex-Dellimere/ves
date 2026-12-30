#!/bin/sh
# Runs as the first program of a Linux kernel in QEMU, and changes both volumes there.
mount -t devtmpfs none /dev
mount -t proc none /proc
exec > /dev/ttyS0 2>&1

for name in fat vfat nls_cp437 nls_ascii loop; do
    insmod /$name.ko
done

for kind in 16 32; do
    mkdir -p /card
    mount -t vfat -o loop /$kind.img /card || echo "NOT MOUNTED $kind"
    cd /card
    md5sum *
    cat /more >> log.txt
    rm "third.bin"
    mv "a longer name.csv" "another and much longer name.csv"
    mkdir -p "a folder/below"

    for number in $(seq 40); do
        echo $number > "a folder/file number $number.txt"
    done

    cat /more > "a folder/below/Größe.txt"
    cd /
    umount /card
    gzip -c /$kind.img | base64 > /dev/ttyS1
    echo "#" > /dev/ttyS1
done

poweroff -f
