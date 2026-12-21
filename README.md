<div align="center">
    <picture>
        <source media="(prefers-color-scheme: dark) and (prefers-reduced-motion: reduce)" srcset="imgs/darkmodetitleredmot.png">
        <source media="(prefers-color-scheme: light) and (prefers-reduced-motion: reduce)" srcset="imgs/litemodetitleredmot.png">
        <source media="(prefers-color-scheme: dark)" srcset="imgs/darkmodetitle.gif">
        <img alt="chyron" src="imgs/litemodetitle.gif">
    </picture>
</div>

<div>&nbsp;</div>

<div align="center">
    <a href="https://ocaml.org"><img alt="OCaml Version" src="https://img.shields.io/endpoint?url=https%3A%2F%2Fgist.githubusercontent.com%2Fjamessouth%2F02d233bcbe9c9402f350cb04a2b2320a%2Fraw%2Fe6b75f64bca044c911921f915d65da6d37575ef3%2Focamlversion.json&style=for-the-badge&logo=ocaml&logoColor=%23ec6813&logoSize=auto&label=ocaml&color=%23ec6813"></a>
    <a href="https://aur.archlinux.org/packages/chyron-bin"><img alt="AUR Version" src="https://img.shields.io/aur/version/chyron-bin?style=for-the-badge&logo=archlinux&logoColor=%231793D1&logoSize=auto&label=AUR&color=%231793D1"></a>
    <a href="https://github.com/jamessouth/chyron/actions"><img alt="GitHub Actions Workflow Status" src="https://img.shields.io/github/actions/workflow/status/jamessouth/chyron/build_release.yml?style=for-the-badge&logo=github&logoColor=%23388659&logoSize=auto&label=Build%20release%20publish&color=%23388659"></a>
</div>

<p>&nbsp;</p>

<div>
    <picture>
        <source media="(prefers-color-scheme: dark)" srcset="imgs/darkmodedesc.png">
        <img alt="description" src="imgs/litemodedesc.png">
    </picture>
</div>

<div>&nbsp;</div>

Chyron is a text scroller for terminals and taskbars. It can scroll text left and right, bounce it side-to-side, and simulate a <a href="https://www.oatfoundry.com/split-flap/#:~:text=What%20is%20a%20Split%20Flap%20display" rel="noopener">split-flap</a> display by rotating characters in-place. I have a lot more planned so stay tuned!

```
$ chyron --help
bounce, scroll, or split-flap TEXT

  chyron SUBCOMMAND

=== subcommands ===

  bounce                     . bounce TEXT left and right
  scroll                     . scroll TEXT left or right
  split-flap                 . alphabetic or random character flipping
  version                    . print version information
  help                       . explain a given subcommand (perhaps recursively)
```

#### All modes have the following flags available:
 * prefix
 * suffix
 * line terminator (newline, return, space)
 * visual (defines `--width` in terms of characters or terminal columns)
 * width

#### Additionally, bounce mode has:
 * cycles
 * endcap character
 * rest (extra added time to first/last frames)
 * sleep (speed)
 * step (by character or by word)

```
$ chyron bounce --help
bounce TEXT left and right

  chyron bounce TEXT [TEXT ...]

Bounce TEXT back and forth by --step every --sleep ms --cycles times. If TEXT
is shorter than --width, an endcap string made of --endcap-char will be added
to each end. Each frame of TEXT prints --width characters, plus any --prefix
and --suffix, plus --terminator. An optional --rest can be given to pause
frames at the ends. Columns --visual not yet implemented.
```

#### Scroll mode has:
 * cycles
 * direction (left, right)
 * endcap character
 * endcap length
 * mode (wrap around or reset)
 * rest (extra added time to first/last frames)
 * sleep (speed)
 * step (by character or by word)

```
$ chyron scroll --help
scroll TEXT left or right

  chyron scroll TEXT [TEXT ...]

Scroll TEXT by --step in --direction and --mode every --sleep ms --cycles times.
An endcap string made of --endcap-char with length --endcap-len will be added
between the end and beginning of TEXT. Each frame of TEXT prints --width --visual
characters or columns, plus any --prefix and --suffix, plus --terminator. An
optional --rest can be given to pause frames at the ends.
```

#### Both split-flap modes have:
 * charsets (lower- and uppercase letters, numbers, symbols 1 and 2, Linux distributions, programming languages, the characters in the input)
 * custom characters
 * cycles
 * flip sleep (speed of flips)
 * justify (left, center, right)
 * sleep (duration that each line is shown after flipping)

#### Additionally, split-flap alpha has:
 * direction (up, down; long/short take their respective paths through the characters)
 * rotations (additional trips through the characters)

```
$ chyron split-flap alpha --help
flip through characters in alphabetical order

  chyron split-flap alpha TEXT [TEXT ...]

Break TEXT into lines and show each --cycles times for --sleep ms per line.
Each character in a line flips orderly in --direction up to --rotations times
through the members of --charsets and --custom-str at a rate of --flip-sleep ms
per flip until the target character is reached. Each line is --justify aligned
and prints --width characters, plus any --prefix and --suffix, plus --terminator.
Columns --visual not yet implemented.
```

#### Split-flap rando has:
 * flip lo bound (minimum number of flips)
 * flip hi bound (maximum number of flips)

```
$ chyron split-flap rando --help
flip through characters in random order

  chyron split-flap rando TEXT [TEXT ...]

Break TEXT into lines and show each --cycles times for --sleep ms per line.
Each character in a line flips randomly through the members of --charsets and
--custom-str between --flip-lo-bound and --flip-hi-bound times at a rate of
--flip-sleep ms per flip. Each line is --justify aligned and prints --width
characters, plus any --prefix and --suffix, plus --terminator. Columns
--visual not yet implemented.
```

<p>&nbsp;</p>

<div>
    <picture>
        <source media="(prefers-color-scheme: dark)" srcset="imgs/darkmodeapp.png">
        <img alt="appearance" src="imgs/litemodeapp.png">
    </picture>
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmfec.png">
        <img alt="running clock" src="imgs/bounce2.gif">
    </picture>

`chyron bounce Frederic Edwin Church - The Heart of the Andes -t CR -r 1000 -o Word`
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmgc.png">
        <img alt="running clock" src="imgs/bounce1.gif">
    </picture>

`chyron bounce Gustave Caillebotte - Les raboteurs de parquet -t CR -r 1000 -w 50`
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmwh.png">
        <img alt="running clock" src="imgs/sflap1.gif">
    </picture>

`chyron split-flap alpha Winslow Homer - The Veteran in a New Field -d Long -t CR -w 22`
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmes.png">
        <img alt="running clock" src="imgs/sflap2.gif">
    </picture>

`chyron split-flap rando Eric Sloane - Autumn Colors -t CR -w 30`
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmam.png">
        <img alt="running clock" src="imgs/scroll2.gif">
    </picture>

`chyron scroll Alphonse Mucha - La Trappistine -d Right -r 1000 -s 147 -t CR -w 40`
</div>

<div>&nbsp;</div>

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmkm.png">
        <img alt="running clock" src="imgs/scroll1.gif">
    </picture>

`chyron scroll Károly Markó the Elder - Camels in a Southern Landscape -m Reset -r 1000 -s 247 -t CR -w 20`
</div>

### Unicode
Some Unicode characters (mainly CJK and Emojis, depending on font) are double-wide characters that occupy two terminal columns. To keep an input with these characters from breaking your design, the `--visual` flag allows you to choose to display a fixed number of characters or columns. With the default `Chars` option, you will see `--width` characters, but they might occupy additional columns if there are double-wide characters. With the `Columns` option, the output will always occupy `--width` columns, but might display fewer characters. Spaces will be printed whenever a double-wide character would be half-on or -off the display. The `Columns` option is currently implemented in scroll mode only. 

<div>
    <picture>
        <source media="(prefers-reduced-motion: reduce)" srcset="imgs/rmuc.png">
        <img alt="running clock" src="imgs/uc.gif">
    </picture>

`chyron scroll Em😖jまs -v Columns -t CR -w 8`
</div>

<p>&nbsp;</p>

<div>
    <picture>
        <source media="(prefers-color-scheme: dark)" srcset="imgs/darkmodeins.png">
        <img alt="installation" src="imgs/litemodeins.png">
    </picture>
</div>

<div>&nbsp;</div>

* install [from the AUR](https://aur.archlinux.org/packages/chyron-bin), or
* download the binary and the license from the [releases page](https://github.com/jamessouth/chyron/releases) to the usual locations in `/usr`, `chmod +x chyron` to make it executable, and check back here for updates

<p>&nbsp;</p>
