#!/bin/sh
cd /Users/russ/projects/early-effect/histos || exit 1
: > .paths-hits.txt
while read -r o; do
  t=$(git cat-file -t "$o" 2>&1)
  if [ "$t" = blob ]; then
    if git cat-file -p "$o" 2>&1 | grep -aqm1 'getParent\|user\.home\|user\.dir'; then
      echo "$o $(git cat-file -s "$o")" >> .paths-hits.txt
    fi
  fi
done < .paths-objects.txt
cat .paths-hits.txt
