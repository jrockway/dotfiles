#!/usr/bin/env bash
# claude-sessions: a tmux popup over every running Claude Code session, showing
# what each one is working on right now; enter jumps to its pane. Bound to
# prefix-a in tmux.conf.
#
#   claude-sessions               pick a session; enter goes to it
#   claude-sessions list          one line per live session (the picker's input)
#   claude-sessions preview PID   one session's overview (the picker's preview)
#
# Sessions that need you sort to the top, newest first: pink when one is
# waiting on a dialog (a permission prompt, a question), green when it sent a
# push notification you haven't answered yet.
#
# Sessions come from Claude Code's registry, one JSON file per running process,
# rather than `claude agents --json`: that drops every session whose display
# name collides with another's, and the derived names collide often (two
# "workspace-90" sessions list as one).
set -euo pipefail
shopt -s nullglob

claude_dir=${CLAUDE_CONFIG_DIR:-$HOME/.claude}
registry_dir=$claude_dir/sessions
projects_dir=$claude_dir/projects
pins_dir=$claude_dir/jj-workspace-pins

# Preview section budgets, in lines after wrapping to the preview's width.
waiting_lines=3
push_lines=3
asked_lines=4
tool_lines=2
said_lines=8
recap_lines=4
# The live screen gets what is left, but only if at least this much is.
screen_min_lines=4
# List column caps; narrower when every value fits.
max_name_width=28
max_ws_width=24

# Winter palette, shared with the Claude statusline.
c_reset=$'\033[0m'
c_bold=$'\033[1m'
c_dim=$'\033[38;5;103m'
c_ice=$'\033[38;5;117m'
c_aurora=$'\033[38;5;141m'
c_lantern=$'\033[38;5;221m'
c_alpenglow=$'\033[38;5;218m'
c_spruce=$'\033[1;38;5;72m'

us=$'\x1f'

# The newest tool call in a transcript, as "Tool: what it does".
tool_call_filter='select(.type == "assistant" and (.isSidechain | not))
    | .message.content[] | select(.type == "tool_use")
    | "\(.name | sub("^mcp__(claude_ai_)?"; "")): \(.input
        | (.description // .command // .file_path // .pattern // .query
           // .prompt // .url // .message // .skill // .)
        | tostring | split("\n")[0])"'

ago() { # epoch seconds -> "4m"
    local s=$(($(date +%s) - $1))
    if ((s < 0)); then
        s=0
    fi
    if ((s < 60)); then
        echo "${s}s"
    elif ((s < 3600)); then
        echo "$((s / 60))m"
    elif ((s < 86400)); then
        echo "$((s / 3600))h"
    else
        echo "$((s / 86400))d"
    fi
}

status_label() { # status, what a waiting session waits for
    case $1 in
    busy) printf '%s● %-7s%s' "$c_lantern" busy "$c_reset" ;;
    idle) printf '%s○ %-7s%s' "$c_dim" idle "$c_reset" ;;
    waiting)
        local why
        case $2 in
        "permission prompt") why=perm ;;
        "input needed") why=asks ;;
        "dialog open") why=dialog ;;
        *) why=${2%% *} ;;
        esac
        printf '%s▲ %-7.7s%s' "$c_alpenglow" "${why:-waiting}" "$c_reset"
        ;;
    *) printf '◌ %-7.7s' "$1" ;;
    esac
}

# Registry file -> pid, kind, status, status-since (epoch s), session id, name,
# cwd, background job id, what a waiting session waits for; unit-separated.
# Prints nothing for spare (pre-warmed) sessions and for files caught mid-write.
registry_entry() {
    local raw
    raw=$(<"$1") || return 0
    jq -r 'select(.spare != true)
        | [.pid, .kind, (.status // "?"),
           ((.statusUpdatedAt // .updatedAt // 0) / 1000 | floor),
           .sessionId, (.name // .sessionId[0:8]), (.cwd // ""), (.jobId // ""),
           (.waitingFor // "")]
        | map(tostring) | join("\u001f")' <<<"$raw" 2>/dev/null || true
}

transcript() { # session id -> transcript path
    local f
    for f in "$projects_dir"/*/"$1.jsonl"; do
        echo "$f"
        return 0
    done
}

# Newest line of transcript $1 containing $2, through jq filter $3. Reads from
# the end and stops at the first match, so a 100 MB transcript costs no more
# than a fresh one.
newest() {
    tac "$1" 2>/dev/null | grep -F -- "$2" | jq -rn "first(inputs | $3)" 2>/dev/null || true
}

# The newest push notification in transcript $1 as push time (epoch s) and
# message, unit-separated, if you haven't answered it: no prompt typed, and no
# question answered or permission granted, since. Reads back only as far as
# your last answer.
unanswered_push() {
    local hit
    hit=$(tac "$1" 2>/dev/null |
        grep -F -e '"name":"PushNotification"' -e '"origin":{"kind":"human"}' -e '"source":"user' |
        jq -rn 'first(inputs | select(.isSidechain | not)
            | if .type == "user" and (.origin.kind == "human"
                    or (.permissionDecision.source // "" | startswith("user"))) then ""
              elif .type == "assistant" and any(.message.content[]?;
                    .type == "tool_use" and .name == "PushNotification") then
                "\(.timestamp)\u001f\(first(.message.content[]
                    | select(.type == "tool_use" and .name == "PushNotification"))
                    | .input.message // "" | gsub("\\s+"; " "))"
              else empty end)' 2>/dev/null || true)
    if [[ -n $hit ]]; then
        printf '%s%s%s\n' "$(date -d "${hit%%"$us"*}" +%s)" "$us" "${hit#*"$us"}"
    fi
}

# What the dialog on a pane's screen asks, as "Title: question", or the
# command for a permission prompt. A pending question never reaches the
# transcript, so the screen is the one place it shows.
dialog_summary() { # pane id
    tmux capture-pane -p -t "$1" 2>/dev/null | awk '
        function trim(s) { gsub(/^[[:space:]]+|[[:space:]]+$/, "", s); return s }
        { line[NR] = $0 }
        END {
            # The dialog runs from the full-width rule above its first option.
            for (i = NR; i > 0 && !opt; i--)
                if (line[i] ~ /^[[:space:]]*(❯[[:space:]]*)?1\.[[:space:]]/) opt = i
            if (!opt) exit
            for (top = opt - 1; top > 0; top--)
                if (line[top] ~ /^[[:space:]]*(─)+[[:space:]]*$/) break
            if (top < 1) exit
            for (i = top + 1; i < opt; i++) {
                s = line[i]
                if (s ~ /^[[:space:]]*│/) { # quoted: the command, or the question
                    sub(/^[[:space:]]*│/, "", s)
                    s = trim(s)
                    quoted = quoted (quoted == "" ? "" : " ") s
                    if (first_quoted == "") first_quoted = s
                    continue
                }
                s = trim(s)
                if (s == "" || s ~ /^(╌|─)+$/ || s ~ /^Tip:/) continue
                if (title == "") {
                    gsub(/←|→|☐|☒|✔/, "", s)
                    gsub(/[[:space:]]+/, " ", s)
                    title = trim(s)
                } else if (s ~ /\?$/) {
                    asks = s
                }
            }
            if (asks ~ /^Do you want to proceed/ && first_quoted != "") {
                detail = first_quoted
            } else if (asks ~ /^Do you want/) {
                detail = asks
            } else if (quoted ~ /\?/) { # the last sentence of the question that asks
                for (e = length(quoted); substr(quoted, e, 1) != "?"; e--) {}
                for (b = e - 1; b > 1; b--)
                    if (substr(quoted, b, 1) ~ /[.?!:]/ && substr(quoted, b + 1, 1) == " ") break
                detail = substr(quoted, b > 1 ? b + 2 : 1, e - (b > 1 ? b + 1 : 0))
            } else {
                detail = first_quoted != "" ? first_quoted : asks
            }
            if (title != "" || detail != "")
                print title (title != "" && detail != "" ? ": " : "") detail
        }' || true
}

# What a waiting session waits for: the dialog on its screen, else for a
# permission prompt the tool call it holds up.
waiting_detail() { # action (a pane id when in a pane), transcript, waitingFor
    local what=""
    if [[ $1 == %* ]]; then
        what=$(dialog_summary "$1")
    fi
    if [[ -z $what && $3 == "permission prompt" && -n $2 ]]; then
        what=$(newest "$2" '"type":"tool_use"' "$tool_call_filter")
    fi
    printf '%s\n' "$what"
}

# A session's jj workspace root when /workspace pinned it, else its cwd.
session_dir() { # session id, cwd
    local root=""
    if [[ -f $pins_dir/$1 ]]; then
        root=$(head -n1 "$pins_dir/$1")
    fi
    if [[ -n $root && -d $root ]]; then
        echo "$root"
    else
        echo "$2"
    fi
}

declare -A pane_id pane_target pane_sort
load_panes() {
    local ppid id sess win
    while IFS=$'\t' read -r ppid id win sess; do
        pane_id[$ppid]=$id
        pane_target[$ppid]=$sess:$win
        printf -v "pane_sort[$ppid]" '%s/%05d' "$sess" "$win"
    done < <(tmux list-panes -a -F $'#{pane_pid}\t#{pane_id}\t#{window_index}\t#{session_name}' 2>/dev/null || true)
}

pane_pid_of() { # pid -> pid of the tmux pane it runs under, if any
    local p=$1
    while [[ $p =~ ^[0-9]+$ ]] && ((p > 1)); do
        if [[ -n ${pane_id[$p]:-} ]]; then
            echo "$p"
            return 0
        fi
        p=$(ps -o ppid= -p "$p" 2>/dev/null | tr -d ' ' || true)
    done
}

# Background sessions are placed by kind, never by process ancestry: their
# daemon is a child of whichever interactive session started it, so it sits
# under that session's pane.
where_is() { # pid, kind, job, name -> sort key, action, target; unit-separated
    local pp
    if [[ $2 == bg ]]; then
        printf '1/%s%sbg:%s%sbg\n' "$4" "$us" "$3" "$us"
        return 0
    fi
    pp=$(pane_pid_of "$1")
    if [[ -n $pp ]]; then
        printf '0/%s%s%s%s%s\n' "${pane_sort[$pp]}" "$us" "${pane_id[$pp]}" "$us" "${pane_target[$pp]}"
    else
        printf '2/%s%s-%s?\n' "$4" "$us" "$us"
    fi
}

list() {
    load_panes
    local f pid kind status since sid name cwd job waiting key action target t title dir
    local push pushed_at event name_color summary what
    local -a rows=()
    local w_target=1 w_name=1 w_ws=1
    for f in "$registry_dir"/*.json; do
        IFS=$us read -r pid kind status since sid name cwd job waiting < <(registry_entry "$f") || continue
        kill -0 "$pid" 2>/dev/null || continue
        IFS=$us read -r key action target < <(where_is "$pid" "$kind" "$job" "$name")
        title="" push=""
        t=$(transcript "$sid")
        if [[ -n $t ]]; then
            title=$(newest "$t" '"type":"ai-title"' '.aiTitle | gsub("\\s+"; " ")')
            if [[ -z $title ]]; then
                title=$(newest "$t" '"type":"last-prompt"' '.lastPrompt | gsub("\\s+"; " ")')
            fi
            push=$(unanswered_push "$t")
        fi
        dir=$(session_dir "$sid" "$cwd")
        dir=${dir##*/}

        # Sessions that need you go first, the one that most recently started
        # needing you on top; the rest keep their window order.
        event=0 name_color=$c_ice summary=${title:-—}
        if [[ -n $push ]]; then
            pushed_at=${push%%"$us"*}
            event=$pushed_at name_color=$c_spruce
            summary="$c_spruce◆ pushed $(ago "$pushed_at") ago: ${push#*"$us"}$c_reset"
        fi
        if [[ $status == waiting ]]; then
            ((since > event)) && event=$since
            what=$(waiting_detail "$action" "$t" "$waiting")
            if [[ -n $what ]]; then
                summary="$c_alpenglow$what$c_reset"
            fi
        fi
        if ((event > 0)); then
            printf -v key '0/%010d' "$((9999999999 - event))"
        else
            key=1/$key
        fi

        rows+=("$key$us$action$us$pid$us$target$us$(status_label "$status" "$waiting")$us$since$us$name_color$us$name$us$dir$us$summary")
        ((${#target} > w_target)) && w_target=${#target}
        ((${#name} > w_name)) && w_name=${#name}
        ((${#dir} > w_ws)) && w_ws=${#dir}
    done
    ((w_name > max_name_width)) && w_name=$max_name_width
    ((w_ws > max_ws_width)) && w_ws=$max_ws_width

    local row label
    for row in "${rows[@]}"; do
        IFS=$us read -r key action pid target label since name_color name dir summary <<<"$row"
        printf '%s\t%s\t%s\t%-*s %s %4s  %s%-*.*s%s  %s%-*.*s%s  %s\n' \
            "$key" "$action" "$pid" "$w_target" "$target" "$label" "$(ago "$since")" \
            "$name_color" "$w_name" "$w_name" "$name" "$c_reset" "$c_aurora" "$w_ws" "$w_ws" "$dir" "$c_reset" "$summary"
    done | sort -t $'\t' -k1,1 | cut -f2-
}

section() { # label, text, max lines, label color; wraps to the preview width
    if [[ -z $2 ]]; then
        return 0
    fi
    local body
    body=$(printf '%s\n' "$2" | grep -v '^[[:space:]]*$' | fold -s -w "$((width - 2))" | sed 's/^/  /' || true)
    if (($(wc -l <<<"$body") > $3)); then
        body="$(head -n "$3" <<<"$body") …"
    fi
    printf '\n%s%s%s\n%s\n' "${4:-$c_dim}" "$1" "$c_reset" "$body"
}

jj_line() { # dir
    local info=""
    if command -v jj >/dev/null; then
        info=$(cd "$1" 2>/dev/null && jj --no-pager --ignore-working-copy log -r @ --no-graph --color never \
            -T 'change_id.shortest(8) ++ " "
                ++ if(bookmarks, "[" ++ bookmarks.map(|b| b.name()).join(",") ++ "] ", "")
                ++ if(description, description.first_line(), "(no description)")' 2>/dev/null || true)
    fi
    if [[ -n $info ]]; then
        printf '%sjj @ %s%s\n' "$c_aurora" "$info" "$c_reset"
    fi
}

preview() { # pid
    local width=${FZF_PREVIEW_COLUMNS:-100} height=${FZF_PREVIEW_LINES:-40}
    local pid kind status since sid name cwd job waiting
    if [[ ! -f $registry_dir/$1.json ]] || ! kill -0 "$1" 2>/dev/null; then
        echo "Session $1 has exited; ctrl-r refreshes the list."
        return 0
    fi
    IFS=$us read -r pid kind status since sid name cwd job waiting < <(registry_entry "$registry_dir/$1.json") || return 0

    load_panes
    local key action target pane="" where
    IFS=$us read -r key action target < <(where_is "$pid" "$kind" "$job" "$name")
    case $action in
    %*) pane=$action where="tmux $target" ;;
    bg:*) where="background, enter runs claude attach $job" ;;
    *) where="not in a pane on this tmux server" ;;
    esac

    local dir t overview push what
    dir=$(session_dir "$sid" "$cwd")
    t=$(transcript "$sid")
    overview=$(
        printf '%s%s%s  %s %s · %s · %s\n' "$c_bold$c_ice" "$name" "$c_reset" \
            "$(status_label "$status" "$waiting")" "$(ago "$since")" "$where" "${dir/#$HOME/\~}"
        jj_line "$dir"
        if [[ -n $t ]]; then
            title=$(newest "$t" '"type":"ai-title"' '.aiTitle')
            if [[ -n $title ]]; then
                printf '%s%s%s\n' "$c_bold" "$title" "$c_reset"
            fi
        fi
        if [[ $status == waiting ]]; then
            what=$(waiting_detail "$action" "$t" "$waiting")
            section "Waiting on you, $(ago "$since")" "${what:-${waiting:-a dialog}}" "$waiting_lines" "$c_alpenglow"
        fi
        if [[ -n $t ]]; then
            push=$(unanswered_push "$t")
            if [[ -n $push ]]; then
                section "Push notification, $(ago "${push%%"$us"*}") ago, not answered yet" "${push#*"$us"}" \
                    "$push_lines" "$c_spruce"
            fi
            section "You asked" "$(newest "$t" '"type":"last-prompt"' '.lastPrompt')" "$asked_lines"
            section "Latest tool call" "$(newest "$t" '"type":"tool_use"' "$tool_call_filter")" "$tool_lines"
            section "Claude said" "$(newest "$t" '"type":"text"' '
                select(.type == "assistant" and (.isSidechain | not))
                | .message.content[] | select(.type == "text") | .text')" "$said_lines"
            recap=$(newest "$t" '"subtype":"away_summary"' '
                "\(.timestamp)\u001f\(.content | sub("\\s*\\(turn off recaps in /config\\)\\s*$"; ""))"')
            if [[ -n $recap ]]; then
                ts=$(date -d "${recap%%"$us"*}" +%s 2>/dev/null || date +%s)
                section "Recap, $(ago "$ts") ago" "${recap#*"$us"}" "$recap_lines"
            fi
        else
            echo "(no transcript found)"
        fi
    )
    printf '%s\n' "$overview"

    local left rule
    left=$((height - $(wc -l <<<"$overview") - 2))
    if [[ -n $pane ]] && ((left >= screen_min_lines)); then
        printf -v rule '%*s' "$((width - 10))" ''
        printf '\n%s── screen %s%s\n' "$c_dim" "${rule// /─}" "$c_reset"
        tmux capture-pane -p -e -t "$pane" 2>/dev/null |
            awk '{ l[NR] = $0 } /[^[:space:]]/ { last = NR } END { for (i = 1; i <= last; i++) print l[i] }' |
            tail -n "$left" || true
    fi
}

pick() {
    local self choice action pid kind status since sid name cwd job waiting
    self=$(printf '%q' "$0")
    choice=$(list | fzf --ansi --layout=reverse --no-sort --info=inline-right \
        --delimiter='\t' --with-nth=3.. \
        --header='enter: go to session · ctrl-r: refresh · esc: close' \
        --with-shell="$BASH -c" \
        --preview="$self preview {2}" --preview-window='down,75%,nowrap,border-top' \
        --bind="ctrl-r:reload($self list)") || return 0
    IFS=$'\t' read -r action pid _ <<<"$choice"
    case $action in
    %*) tmux switch-client -t "$action" ;;
    bg:*)
        IFS=$us read -r pid kind status since sid name cwd job waiting < <(registry_entry "$registry_dir/$pid.json") || true
        tmux new-window -c "${cwd:-$HOME}" -n "${name:-claude}" "claude attach ${action#bg:}"
        ;;
    *) tmux display-message "claude-sessions: session $pid isn't in a pane on this tmux server" ;;
    esac
}

case ${1:-pick} in
pick) pick ;;
list) list ;;
preview) preview "${2:?usage: claude-sessions preview PID}" ;;
*)
    echo "usage: claude-sessions [list | preview PID]" >&2
    exit 2
    ;;
esac
