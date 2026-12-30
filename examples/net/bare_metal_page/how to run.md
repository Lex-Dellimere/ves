# A web page from bare metal

A RISC-V machine in QEMU has no operating system, only this one program in Ves. It drives the network card, speaks TCP and
answers your browser.

Type the commands in the folder `veslang`.

```bash
build/ves build examples/net/bare_metal_page
```

```bash
qemu-system-riscv32 -M virt -bios none -nographic -global virtio-mmio.force-legacy=false -device virtio-net-device,netdev=n,bus=virtio-mmio-bus.0 -netdev user,id=n,hostfwd=tcp:127.0.0.1:8020-:80 -kernel examples/net/bare_metal_page/build/program
```

It writes `the network card runs`. Open `http://127.0.0.1:8020` in a browser. Ctrl A and then X ends QEMU.
