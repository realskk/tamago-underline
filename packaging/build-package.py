#!/usr/bin/env python3
"""Build the standalone source-only package.el tar."""
import argparse
import hashlib
import io
from pathlib import Path
import re
import tarfile

def main():
    root = Path(__file__).resolve().parent.parent
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    output = args.output.expanduser().resolve()
    if output.exists():
        parser.error('Choose a new output directory')
    version = re.search(r'^;; Version: (\S+)$', (root / 'tamago-underline.el').read_text(), re.M).group(1)
    name = f'tamago-underline-{version}'
    output.mkdir(parents=True)
    archive = output / f'{name}.tar'
    with tarfile.open(archive, 'w', format=tarfile.USTAR_FORMAT) as tar:
        for filename in ('tamago-underline.el', 'README.org', 'COPYING'):
            path = root / filename
            info = tar.gettarinfo(str(path), arcname=f'{name}/{filename}')
            info.uid = info.gid = 0
            info.uname = info.gname = ''
            info.mtime = 0
            with path.open('rb') as stream:
                tar.addfile(info, stream)
        data = (f'(define-package "tamago-underline" "{version}" "Optional Tamago underlining" '
                '\'((emacs "26.1")) :url "https://github.com/realskk/tamago-underline")\n').encode()
        info = tarfile.TarInfo(f'{name}/tamago-underline-pkg.el')
        info.size = len(data)
        tar.addfile(info, io.BytesIO(data))
    digest = hashlib.sha256(archive.read_bytes()).hexdigest()
    (output / 'SHA256SUMS').write_text(f'{digest}  {archive.name}\n')
    print(archive)

if __name__ == '__main__':
    main()
