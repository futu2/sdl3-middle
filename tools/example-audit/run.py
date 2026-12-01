#!/usr/bin/env python3
"""Linux headless comparison with an already downloaded SDL source checkout."""
import argparse
import concurrent.futures
import os
from pathlib import Path
import shlex
import subprocess

ROOT = Path(__file__).resolve().parents[2]
TOOLS = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('executable', type=Path, help='Haskell executable (cabal list-bin exe:sdl3-middle)')
    parser.add_argument('sdl_source', type=Path, help='SDL source tree, see docs/example-audit.md for revision')
    parser.add_argument('output', type=Path, help='directory for binaries and per-example logs')
    parser.add_argument('--live-clock', action='store_true', help='do not pin SDL ticks to the frame number')
    parser.add_argument('--only', action='append', default=[], help='only run a named entry (repeatable)')
    args = parser.parse_args()
    hs = args.executable.resolve()
    source = args.sdl_source.resolve()
    out = args.output.resolve()
    bins = out / 'c-bin'
    bins.mkdir(parents=True, exist_ok=True)
    cc = shlex.split(os.environ.get('CC', 'cc'))
    flags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', '--libs', 'sdl3'], text=True))
    version = subprocess.check_output(['pkg-config', '--modversion', 'sdl3'], text=True).strip()
    use_shim = tuple(map(int, version.split('.')[:2])) <= (3, 4)
    probe = out / 'probe.so'
    subprocess.run(cc + ['-shared', '-fPIC', '-o', str(probe), str(TOOLS / 'probe.c'), '-ldl'] + flags, check=True)
    for name in ['icon2x.png', 'gamepad_front.png', 'sample.wav', 'sword.wav', 'sample.png', 'speaker.png']:
        asset = source / 'test' / name
        if not asset.is_file():
            raise FileNotFoundError(asset)
        (bins / name).unlink(missing_ok=True)
        (bins / name).symlink_to(asset)
    keys = [line.split(' — ', 1)[0].strip() for line in subprocess.check_output([hs, '+RTS', '-N2', '-RTS'], text=True).splitlines() if ' — ' in line]

    if args.only:
        unknown = set(args.only) - set(keys)
        if unknown:
            parser.error('unknown examples: ' + ', '.join(sorted(unknown)))
        keys = args.only

    def pair(key):
        directory = out / key
        directory.mkdir(parents=True, exist_ok=True)
        group, _, example = key.partition('/')
        c = bins / key.replace('/', '-')
        upstream = list((source / 'examples' / group).glob(f'[0-9][0-9]-{example}/*.c')) if example else []
        compiles = False
        if upstream:
            cmd = cc + ['-O2', '-o', str(c)]
            if use_shim:
                cmd += ['-include', str(TOOLS / 'png-compat.h')]
            build = subprocess.run(cmd + list(map(str, upstream)) + flags + ['-lSDL3_test', '-lm'], capture_output=True, text=True)
            (directory / 'c-build.log').write_text(build.stdout + build.stderr)
            compiles = build.returncode == 0

        def run(kind, command):
            folder = directory / kind
            folder.mkdir(exist_ok=True)
            env = dict(os.environ, SDL_VIDEODRIVER='offscreen', SDL_RENDER_DRIVER='software',
                       SDL_AUDIODRIVER='dummy', SDL_MAIN_CALLBACK_RATE='60', LD_PRELOAD=str(probe),
                       XDG_DATA_HOME=str(folder / 'data'), XDG_CONFIG_HOME=str(folder / 'config'),
                       sdl3_middle_datadir=str(ROOT), AUDIT_PIXELS=str(folder / 'first.bmp'), AUDIT_EXAMPLE=key)
            if not args.live_clock:
                env['AUDIT_CLOCK'] = '1'
            env['SDL_PREFERRED_LOCALES'] = 'fr_CA,en_US,ja'
            env['AUDIT_IMAGE'] = str(ROOT / 'example/assets/icon2x.png')
            if key.startswith('input/'):
                env['AUDIT_INPUT'] = '1'
            if key == 'demo/bytepusher':
                rom = directory / 'test.rom'
                # A constant red palette index, one nonzero audio sample, and a looping NOP.
                data = bytearray(0x20000)
                data[:17] = bytes([0, 0, 0, 0, 8, 1, 0, 2, 0, 0, 17, 0, 0, 17, 0, 0, 8])
                data[0x10000:] = bytes([180]) * 0x10000
                data[0x200] = 42
                rom.write_bytes(data)
                env['AUDIT_ROM'] = str(rom)
            try:
                result = subprocess.run(command, env=env, cwd=folder, capture_output=True, timeout=20)
                status, output = result.returncode, result.stdout + result.stderr
            except subprocess.TimeoutExpired as error:
                status, output = 'timeout', (error.stdout or b'') + (error.stderr or b'')
            log = output.decode(errors='replace')
            (folder / 'run.log').write_text(log)
            frames = [line for line in log.splitlines() if line.startswith('audit frame=')]
            counts = next((line for line in log.splitlines() if line.startswith('audit present=')), 'no counter output')
            return status, frames, counts

        c_result = run('c', [c]) if compiles else ('build failed' if upstream else 'no counterpart', [], '')
        hs_result = run('hs', [hs, '--frames', '30', key, '+RTS', '-N2', '-RTS'])
        agree = sum(a == b for a, b in zip(c_result[1], hs_result[1]))
        return f'{key:30} C={str(c_result[0]):14} Haskell={hs_result[0]}  matching frames={agree}  C: {c_result[2]} | Haskell: {hs_result[2]}'

    with concurrent.futures.ThreadPoolExecutor(max_workers=4) as pool:
        for result in pool.map(pair, keys):
            print(result, flush=True)


if __name__ == '__main__':
    main()
