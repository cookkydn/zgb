![banner](./img/banner.png)
# ZGB


> [!WARNING] 
> This project is currently not building anymore due to the release of zig 0.17.0  
> However the branch `dvui-testing` (where I try to change the ui lib to DVUI) is up to date (still on zig 0.16.0 but on a pinned version)

ZGB is a gameboy emulator written in zig !
This started more as a learning project than a real thing, but now I quite like it.
There are still a lot of work pending, but it's usable for some games.

It uses sokol and cimgui for the UI, and a custom engine for the emulator part

# How to use
1. Install zig if it's not done yet
2. Download the zip file of the project
3. run the following command
```sh
# dev mode
zig build run

# build
zig build -Doptimize=fast
./zig-out/bin/zgb
```

# What does ZGB mean ?
Simply **Zig GameBoy** :wink:  
Yes, I didn't work hard on it

# Contributions
Contributions are welcome !
If you want to add any feature or fix a bug, please open a PR I will be happy to check it with you !


# Licence
This program is under the `GPL-3.0` licence, meaning you can freely use it for commercial or private use, but you must disclose the sources.  
There are a few others things to check, please read [the full licence](./LICENCE.md) before going further.

# Credits
- Elouann NICOLAS

# Thanks
- [pandocs](https://gbdev.io/pandocs/) for it's huge amount of informations and details
