![banner](./img/banner.png)
# ZGB


> [!WARNING] 
> This project is currently not building anymore
> Due to the release of zig 0.17.x, some lib files (at least on my computer) are not building, and dependencies are still not up to date
> 
> So I will either
> 1. Wait until the dependencies updates
> 2. Take the time to fix the dependencies myself (which can take quite some time)
> 3. Change dependencies (which will take a lot of time)
> 
> It is even more sad because I changed computer recently and lost the previous build, so even I can't use my previously fine working program :cry:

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
