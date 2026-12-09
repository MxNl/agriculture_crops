#!/usr/bin/env bash
# Claude Code hook (PreToolUse, Bash): checks a git commit before Claude runs
# it, and stops git push (the user pushes himself). Exit 2 blocks the command;
# the message on stderr goes back to Claude. Runs in Git Bash on Windows too;
# the R parse check is skipped where Rscript is not on the PATH.

input=$(cat)
cd "${CLAUDE_PROJECT_DIR:-.}" || exit 0

# the command of the tool call (jq where available, else the whole input);
# git counts at the start of a command, not in a commit message
if command -v jq >/dev/null 2>&1; then
  cmd=$(printf '%s' "$input" | jq -r '.tool_input.command // empty')
else
  cmd=$input
fi

if printf '%s' "$cmd" | grep -qE '(^|[;&|])[[:space:]]*git([[:space:]]+-c[[:space:]]+[^[:space:]]+)*[[:space:]]+push\b'; then
  echo "Blocked: never push. The user applies the patches and pushes himself." >&2
  exit 2
fi
printf '%s' "$cmd" | grep -qE '(^|[;&|])[[:space:]]*git([[:space:]]+-c[[:space:]]+[^[:space:]]+)*[[:space:]]+commit\b' || exit 0

problems=()

# 1. no Claude as author or co-author
name=$(printf '%s' "$cmd" | grep -oE 'user\.name=[^[:space:]]+' | head -1 | cut -d= -f2)
email=$(printf '%s' "$cmd" | grep -oE 'user\.email=[^[:space:]]+' | head -1 | cut -d= -f2)
name=${name:-$(git config user.name)}
email=${email:-$(git config user.email)}
if printf '%s %s' "$name" "$email" | grep -qiE 'claude|anthropic'; then
  problems+=("author is '$name <$email>': commit with git -c user.name=MN -c user.email=trashmail.mn@posteo.de commit")
fi
if printf '%s' "$cmd" | grep -qiE 'co-authored-by|claude-session|generated with \[?claude'; then
  problems+=("the commit message has a Claude attribution line (Co-Authored-By, Claude-Session, Generated with): leave it out")
fi

# files the commit may take: changed tracked files and untracked, not
# ignored files
mapfile -t files < <( { git diff HEAD --name-only --diff-filter=ACMR; git ls-files --others --exclude-standard; } | sort -u )

# 2. local settings and confidential data stay out
for f in "${files[@]}"; do
  case "$f" in
    definitions.local.yml|*PAPA*|*papa_aufwandmengen*|*.Rdata|*.RData|*.xlsx|*.xls)
      problems+=("$f must not be committed (local settings or PAPA data)") ;;
  esac
done
if git ls-files --error-unmatch definitions.local.yml >/dev/null 2>&1; then
  problems+=("definitions.local.yml is tracked: remove it with git rm --cached")
fi

# 3. no share or drive paths in the added lines (only definitions.local.yml
# holds them; //fileshare/ is the placeholder of definitions.yml)
text_files=()
for f in "${files[@]}"; do
  # (the hook itself holds the patterns)
  case "$f" in *.svg|*.png|*.pdf|.claude/hooks/check_git.sh) ;; *) [ -f "$f" ] && text_files+=("$f") ;; esac
done
added=$( { git diff HEAD --unified=0 --no-color -- "${text_files[@]}" 2>/dev/null | grep '^+' | grep -v '^+++';
           for f in $(git ls-files --others --exclude-standard); do
             case "$f" in *.svg|*.png|*.pdf|.claude/hooks/check_git.sh) ;; *) [ -f "$f" ] && grep -I '' "$f" | sed 's/^/+/' ;; esac
           done; } )
paths=$(printf '%s\n' "$added" | LC_ALL=C grep -nE '\\\\[A-Za-z0-9]|(^|[^A-Za-z0-9])[A-Za-z]:[\\/][A-Za-z]|(^|[[:space:]"'"'"'(=])//[A-Za-z0-9]' | grep -v '//fileshare/' | head -5)
if [ -n "$paths" ]; then
  problems+=("possible share or drive path in the added lines (only definitions.local.yml may hold one):
$paths")
fi

# 4. special characters in R strings as \uXXXX escapes (comments may hold
# them)
r_files=()
for f in "${text_files[@]}"; do
  case "$f" in *.R|*.r) r_files+=("$f") ;; esac
done
if [ ${#r_files[@]} -gt 0 ]; then
  special=$(LC_ALL=C grep -nP '[^\x00-\x7F]' "${r_files[@]}" /dev/null | LC_ALL=C grep -vP '^\S+:\d+:\s*#' | head -5)
  if [ -n "$special" ]; then
    problems+=("special characters in R code: write them as \\uXXXX escapes:
$special")
  fi
  # 5. the R files parse
  if command -v Rscript >/dev/null 2>&1; then
    parse=$(Rscript -e 'for (f in commandArgs(TRUE)) tryCatch(parse(f, encoding = "UTF-8"), error = function(e) cat(f, ": ", conditionMessage(e), "\n", sep = ""))' "${r_files[@]}" 2>&1 | grep -v OpenBLAS)
    [ -n "$parse" ] && problems+=("R files that do not parse:
$parse")
  fi
fi

if [ ${#problems[@]} -gt 0 ]; then
  echo "Commit blocked by .claude/hooks/check_git.sh:" >&2
  for p in "${problems[@]}"; do echo "- $p" >&2; done
  exit 2
fi
exit 0
