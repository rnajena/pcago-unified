#!/bin/sh
# Print the Debian packages that provide the shared libraries linked by R and all
# installed R packages (every *.so below the given directories). Used by the builder
# stage of Dockerfile_server so the runtime stage can keep exactly these and purge
# compilers and -dev packages.
#   usage: runtime-deps.sh DIR... > packages.txt
set -eu
LD_LIBRARY_PATH=/usr/local/lib/R/lib find "$@" -name '*.so*' -type f -exec ldd {} + 2>/dev/null \
  | awk '/=> \// { print $3 }' | sort -u \
  | while read -r lib; do
      real=$(realpath "$lib")
      # merged /usr: dpkg may have registered the file under /lib or /usr/lib
      for f in "$lib" "$real" "/usr$lib" "/usr$real" "${real#/usr}"; do
        pkg=$(dpkg -S "$f" 2>/dev/null | head -1 | cut -d: -f1) && [ -n "$pkg" ] && { echo "$pkg"; break; }
      done
    done \
  | grep -v -- '-dev$' | sort -u
