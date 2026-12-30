# Answer pings from bare metal

A RISC-V machine in QEMU has no operating system, only this one program in Ves. It drives the network card and answers pings.

Type the commands in the folder `veslang`.

```bash
build/ves build examples/net/answer_pings
```

The next command joins the card to a cable of its own on this computer, which takes the rights of an administrator.

```bash
sudo ip tuntap add dev ves0 mode tap user $USER
```

```bash
sudo ip addr add 10.0.2.2/24 dev ves0
```

```bash
sudo ip link set ves0 up
```

```bash
qemu-system-riscv32 -M virt -bios none -nographic -global virtio-mmio.force-legacy=false -device virtio-net-device,netdev=n,bus=virtio-mmio-bus.0 -netdev tap,id=n,ifname=ves0,script=no,downscript=no -kernel examples/net/answer_pings/build/program
```

Then `ping 10.0.2.15` in another terminal gets answers. Ctrl A and then X ends QEMU, and this command takes the cable away again.

```bash
sudo ip link delete ves0
```
