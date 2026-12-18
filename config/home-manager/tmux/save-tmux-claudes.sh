#!/usr/bin/env bash
# save-tmux-claudes: write down what runs in every tmux tab, so the layout
# survives a tmux restart or a reboot.
#
#   save-tmux-claudes              ask each Claude session for a restore note, then save
#   save-tmux-claudes --no-ask     save without typing into any session
#   save-tmux-claudes --wait SECS  how long to wait for the notes
#   save-tmux-claudes -L NAME      use the tmux server on socket NAME
#   save-tmux-claudes -o DIR       write the restore directory to DIR
#
# The result is ~/restore-session-<timestamp>/:
#   restore.sh          recreates every tmux session, window and pane, and
#                       resumes the Claude Code session that was in each
#   notes/<session>.md  what that session says it needs to get going again
#   files/<session>/    files it copied out of /tmp for that
#   report.txt          what this run printed
#
# A resumed Claude session gets its conversation back, but not what it had
# running: its background shells and monitors die with the process. So each
# session is asked, by typing a prompt into it, to write a restore note, and
# restore.sh opens the sessions that need it with "you are back, read your
# note". A session is typed into only while it is idle at an empty prompt box:
# a busy one is waited for, and one that shows a dialog or holds text you
# typed is left alone and reported. Ctrl-C during the wait saves with the
# notes written so far.
#
# Only Claude sessions and idle shells come back. A tab running anything else
# is reported and comes back as a shell in the same directory.
#
# Sessions come from Claude Code's registry, one JSON file per running
# process, as in claude-sessions.
set -euo pipefail
shopt -s nullglob

claude_dir=${CLAUDE_CONFIG_DIR:-$HOME/.claude}
registry_dir=$claude_dir/sessions
projects_dir=$claude_dir/projects
pins_dir=$claude_dir/jj-workspace-pins

# Waiting for restore notes. Every session is asked at once, so this bounds
# the slowest session's turn, not the sum of them; a small session on Haiku
# took up to a minute.
note_wait_s=600
# How much of an unsent draft a warning quotes.
draft_quote_chars=80
poll_s=2
# Between typing a prompt and pressing Enter, so the prompt box has the text.
type_settle_s=1
# In restore.sh: the gap between Claude launches, and how long a new pane's
# shell gets to draw its prompt before the command is typed anyway.
launch_stagger_s=1
shell_ready_s=5

# A pane running one of these, with no child process, is an idle shell.
shells=" bash zsh fish sh dash ksh "
# Registry statuses in which the prompt box takes a new prompt right away.
typeable=" idle shell "

# Launch flags that carry over to the resumed session, by the values each
# takes. --model carries over as the model of the session's newest reply.
# Everything else on the command line, such as an opening prompt, is dropped
# and reported.
carry_none=" --dangerously-skip-permissions "
carry_one=" --effort --name -n --permission-mode --settings --agent "
carry_optional=" --remote-control "
carry_many=" --add-dir "
# How the prompts this script and restore.sh type begin. A session that
# restore.sh opened with one has it on its command line, which is no news.
own_prompt_start="save-tmux-claudes, "
# How much of a dropped launch argument a warning quotes.
dropped_quote_chars=80
# Flags that chose which session to open; --resume <id> stands in for them.
select_none=" --continue -c --fork-session "
select_one=" --session-id "
select_optional=" --resume -r "

us=$'\x1f'

die() {
    echo "save-tmux-claudes: $*" >&2
    exit 1
}

usage() {
    cat <<'EOF'
usage: save-tmux-claudes [--no-ask] [--wait SECS] [-L NAME] [-o DIR]
  --no-ask     save without typing into any Claude session
  --wait SECS  how long to wait for restore notes (default 600)
  -L NAME      use the tmux server on socket NAME
  -o DIR       write the restore directory to DIR
EOF
}

sq() { # one word, quoted for a shell only when it needs it
    if [[ $1 =~ ^[A-Za-z0-9_./:=@%+,-]+$ ]]; then
        printf '%s' "$1"
    else
        printf "'%s'" "${1//\'/\'\\\'\'}"
    fi
}

tilde() { # a path, with the home directory as ~
    printf '%s' "${1/#$HOME/\~}"
}

declare -A ppid_of=() comm_of=() children_of=()
load_processes() {
    local pid ppid comm
    while read -r pid ppid comm; do
        comm=${comm##*/}
        ppid_of[$pid]=$ppid
        comm_of[$pid]=${comm#-}
        children_of[$ppid]+="$pid "
    done < <(ps -eo pid=,ppid=,comm=)
}

# This script's own process and its ancestors: the shell it was started from
# still counts as idle.
declare -A own_process=()
load_own_processes() {
    local p=$$
    while [[ -n $p ]] && ((p > 1)); do
        own_process[$p]=1
        p=${ppid_of[$p]:-}
    done
}

proc_start() { # pid -> its start time as /proc counts it, the registry's procStart
    local stat
    stat=$(<"/proc/$1/stat") || return 0
    stat=${stat##*) }
    # shellcheck disable=SC2086
    set -- $stat
    echo "${20:-}"
}

is_live() { # pid, procStart: a recycled pid is not the session
    kill -0 "$1" 2>/dev/null || return 1
    if [[ -z $2 || ! -r /proc/$1/stat ]]; then
        return 0
    fi
    [[ $(proc_start "$1") == "$2" ]]
}

# Registry file -> pid, kind, session id, name, cwd, procStart; unit-separated.
# Prints nothing for spare (pre-warmed) sessions and for files caught mid-write.
registry_entry() {
    local raw
    raw=$(<"$1") || return 0
    jq -r 'select(.spare != true)
        | [.pid, .kind, .sessionId, (.name // .sessionId[0:8]), (.cwd // ""), (.procStart // "")]
        | map(tostring) | join("\u001f")' <<<"$raw" 2>/dev/null || true
}

registry_status() { # claude pid -> status and what a waiting session waits for
    local raw
    raw=$(<"$registry_dir/$1.json") 2>/dev/null || return 0
    jq -r '[(.status // "?"), (.waitingFor // "")] | join("\u001f")' <<<"$raw" 2>/dev/null || true
}

transcript_of() { # session id -> transcript path
    local f
    for f in "$projects_dir"/*/"$1.jsonl"; do
        echo "$f"
        return 0
    done
}

# Newest value of jq filter $2 in transcript $1, among lines containing $3.
# Reads from the end and stops at the first match.
newest() {
    tac "$1" 2>/dev/null | grep -F -- "$3" | jq -rn "first(inputs | $2)" 2>/dev/null || true
}

last_model() { # transcript -> the model of the session's newest reply
    newest "$1" 'select(.type == "assistant" and (.isSidechain | not))
        | .message.model // empty | select(startswith("<") | not)' '"type":"assistant"'
}

# The tmux panes, in tmux's own order: by session, window, pane.
p_session=() p_windex=() p_wname=() p_auto=() p_layout=() p_wactive=() p_width=() p_height=()
p_wpanes=() p_pindex=() p_id=() p_pid=() p_path=() p_active=()
p_kind=() p_claude=() p_direct=() p_what=()
declare -A pane_of_pid=()
load_panes() {
    local format n session windex wname auto layout wactive width height wpanes pindex id pid path active
    format="#{session_name}$us#{window_index}$us#{window_name}$us#{automatic-rename}$us#{window_layout}"
    format+="$us#{window_active}$us#{window_width}$us#{window_height}$us#{window_panes}$us#{pane_index}"
    format+="$us#{pane_id}$us#{pane_pid}$us#{pane_current_path}$us#{pane_active}"
    while IFS=$us read -r session windex wname auto layout wactive width height wpanes pindex id pid path active; do
        n=${#p_id[@]}
        p_session[n]=$session p_windex[n]=$windex p_wname[n]=$wname p_auto[n]=$auto p_layout[n]=$layout
        p_wactive[n]=$wactive p_width[n]=$width p_height[n]=$height p_wpanes[n]=$wpanes p_pindex[n]=$pindex
        p_id[n]=$id p_pid[n]=$pid p_path[n]=$path p_active[n]=$active
        p_kind[n]="" p_claude[n]="" p_direct[n]=0 p_what[n]=""
        pane_of_pid[$pid]=$n
    done < <("${tmux[@]}" list-panes -a -F "$format")
}

pane_place() { # pid -> index of the pane it runs under and how many processes down, if any
    local p=$1 depth=0
    while [[ -n $p ]] && ((p > 1)); do
        if [[ -n ${pane_of_pid[$p]:-} ]]; then
            echo "${pane_of_pid[$p]} $depth"
            return 0
        fi
        p=${ppid_of[$p]:-}
        depth=$((depth + 1))
    done
}

where() { # pane index -> session:window, with the pane when the window has several
    local at="${p_session[$1]}:${p_windex[$1]}"
    if ((p_wpanes[$1] > 1)); then
        at+=".${p_pindex[$1]}"
    fi
    printf '%s' "$at"
}

uncarry() { # flag: forgets an earlier copy of it and its value, so the last one given wins
    local -a kept=()
    local j=0
    while ((j < ${#carried[@]})); do
        if [[ ${carried[j]} == "$1" ]]; then
            if [[ $carry_one == *" $1 "* ]]; then
                j=$((j + 1))
            fi
        elif [[ ${carried[j]} != "$1="* ]]; then
            kept+=("${carried[j]}")
        fi
        j=$((j + 1))
    done
    carried=("${kept[@]}")
}

# A Claude session's launch command line, sorted into the flags to launch it
# with again, the model it named, and the words that are dropped.
carried=() dropped=()
launch_model=""
split_launch_args() { # the process's argv
    local -a argv=("$@")
    local i=1 count=$# word flag inline
    carried=() dropped=() launch_model=""
    case ${argv[0]##*/} in
    node | bun) i=2 ;;
    esac
    while ((i < count)); do
        word=${argv[i]}
        i=$((i + 1))
        flag=$word inline=0
        if [[ $word == --*=* ]]; then
            flag=${word%%=*} inline=1
        fi
        if [[ $flag == --model ]]; then
            if ((inline)); then
                launch_model=${word#*=}
            elif ((i < count)); then
                launch_model=${argv[i]}
                i=$((i + 1))
            fi
        elif [[ $carry_none == *" $flag "* ]]; then
            uncarry "$flag"
            carried+=("$word")
        elif [[ $carry_one == *" $flag "* ]]; then
            uncarry "$flag"
            carried+=("$word")
            if ((!inline && i < count)); then
                carried+=("${argv[i]}")
                i=$((i + 1))
            fi
        elif [[ $carry_optional == *" $flag "* ]]; then
            carried+=("$word")
            if ((!inline && i < count)) && [[ ${argv[i]} != -* ]]; then
                carried+=("${argv[i]}")
                i=$((i + 1))
            fi
        elif [[ $carry_many == *" $flag "* ]]; then
            carried+=("$word")
            while ((!inline && i < count)) && [[ ${argv[i]} != -* ]]; do
                carried+=("${argv[i]}")
                i=$((i + 1))
            done
        elif [[ $select_none == *" $flag "* ]]; then
            :
        elif [[ $select_one == *" $flag "* ]]; then
            if ((!inline && i < count)); then
                i=$((i + 1))
            fi
        elif [[ $select_optional == *" $flag "* ]]; then
            if ((!inline && i < count)) && [[ ${argv[i]} != -* ]]; then
                i=$((i + 1))
            fi
        elif [[ $word != "$own_prompt_start"* ]]; then
            if ((${#word} > dropped_quote_chars)); then
                word="${word:0:dropped_quote_chars}…"
            fi
            dropped+=("$word")
        fi
    done
}

# The Claude sessions that sit in a pane, by process id.
claude_pids=() unplaced=()
declare -A s_sid=() s_name=() s_cwd=() s_pane=() s_depth=() s_transcript=() s_model=() s_pin=()
declare -A s_flags=() s_dropped=()
load_sessions() {
    local f pid kind sid name cwd start n depth other
    for f in "$registry_dir"/*.json; do
        IFS=$us read -r pid kind sid name cwd start < <(registry_entry "$f") || continue
        is_live "$pid" "$start" || continue
        n="" depth=""
        read -r n depth < <(pane_place "$pid") || true
        if [[ $kind != interactive || -z $n ]]; then
            unplaced+=("$name ($kind, pid $pid)")
            continue
        fi
        other=${p_claude[n]}
        if [[ -n $other ]]; then
            # Two sessions under one pane: the pane's own is the one nearer to it.
            if ((depth < s_depth[$other])); then
                unplaced+=("${s_name[$other]} (started from inside $name, pid $other)")
            else
                unplaced+=("$name (started from inside ${s_name[$other]}, pid $pid)")
                continue
            fi
        fi
        p_claude[n]=$pid
        s_sid[$pid]=$sid s_name[$pid]=$name s_cwd[$pid]=$cwd s_pane[$pid]=$n s_depth[$pid]=$depth
    done
}

describe_session() { # claude pid: its transcript, model, pin and launch flags
    local pid=$1 n=${s_pane[$1]} sid=${s_sid[$1]} model
    local -a argv=()
    p_kind[n]=claude
    if [[ ${p_pid[n]} == "$pid" ]]; then
        p_direct[n]=1
    fi
    s_transcript[$pid]=$(transcript_of "$sid")
    s_pin[$pid]=""
    if [[ -f $pins_dir/$sid ]]; then
        s_pin[$pid]=$(head -n1 "$pins_dir/$sid")
    fi
    if [[ -r /proc/$pid/cmdline ]]; then
        mapfile -d '' -t argv <"/proc/$pid/cmdline"
    else
        read -ra argv < <(ps -o args= -p "$pid") || true
    fi
    split_launch_args "${argv[@]}"
    model=""
    if [[ -n ${s_transcript[$pid]} ]]; then
        model=$(last_model "${s_transcript[$pid]}")
    fi
    s_model[$pid]=${model:-$launch_model}
    if [[ -n ${s_model[$pid]} ]]; then
        carried+=(--model "${s_model[$pid]}")
    fi
    s_flags[$pid]=$(
        IFS=$us
        printf '%s' "${carried[*]}"
    )
    s_dropped[$pid]=${dropped[*]}
}

describe_other_pane() { # pane index: an idle shell, or what it runs
    local n=$1 pid=${p_pid[$1]} child running=""
    for child in ${children_of[$pid]:-}; do
        if [[ -z ${own_process[$child]:-} ]]; then
            running+="${running:+; }$(ps -o args= -p "$child" 2>/dev/null | cut -c1-120 || true)"
        fi
    done
    if [[ $shells == *" ${comm_of[$pid]:-} "* ]]; then
        if [[ -z $running ]]; then
            p_kind[n]=shell
            return 0
        fi
    else
        running=$(ps -o args= -p "$pid" 2>/dev/null | cut -c1-120 || true)
    fi
    p_kind[n]=other
    p_what[n]=${running:-${comm_of[$pid]:-unknown}}
}

# Whether a pane shows Claude Code's prompt box with nothing typed in it: the
# cursor sits on a "❯" line between two rules (the upper one ends in the
# session's name when it has one), and what follows the "❯" is at most dim
# text, a suggestion that typing replaces.
prompt_state() { # pane id -> empty | absent | draft, a tab, and the text on the cursor's line
    local cursor_y
    cursor_y=$("${tmux[@]}" display-message -p -t "$1" '#{cursor_y}' 2>/dev/null) || cursor_y=""
    if [[ -z $cursor_y ]]; then
        echo absent
        return 0
    fi
    "${tmux[@]}" capture-pane -e -p -t "$1" 2>/dev/null | awk -v row="$((cursor_y + 1))" '
        function plain(s) { gsub(/\033\[[0-9;:]*m/, "", s); return s }
        { line[NR] = $0 }
        END {
            if (plain(line[row - 1]) !~ /^(─){10}/ || plain(line[row + 1]) !~ /^(─){10}/) {
                print "absent"
                exit
            }
            typed = line[row]
            gsub(/\033\[2m[^\033]*/, "", typed)
            typed = plain(typed)
            if (typed !~ /^❯/) {
                print "absent"
                exit
            }
            sub(/^❯/, "", typed)
            gsub(/\302\240/, "", typed)
            sub(/^[[:space:]]+/, "", typed)
            sub(/[[:space:]]+$/, "", typed)
            print (typed == "" ? "empty" : "draft\t" typed)
        }' || echo absent
}

# Says "ok" only after every check passed, so a check that died says no.
can_type() { # claude pid -> "ok" when its prompt box can take a prompt now, else why not
    local status="" waiting="" box
    IFS=$us read -r status waiting < <(registry_status "$1") || true
    if [[ -z $status ]] || ! kill -0 "$1" 2>/dev/null; then
        echo "it exited"
        return 0
    fi
    case $status in
    busy)
        echo "busy"
        return 0
        ;;
    waiting)
        echo "waiting on you (${waiting:-a dialog})"
        return 0
        ;;
    esac
    if [[ $typeable != *" $status "* ]]; then
        echo "in state \"$status\""
        return 0
    fi
    box=$(prompt_state "${p_id[${s_pane[$1]}]}") || box=absent
    case $box in
    empty) echo ok ;;
    draft*) echo "its prompt box holds unsent text: \"${box:6:draft_quote_chars}\"" ;;
    *) echo "no empty prompt box on its screen" ;;
    esac
}

note_prompt() { # session id -> the prompt that asks a session for its restore note
    printf '%s' "${own_prompt_start}a script the user just ran, typed this. tmux is about to be restarted and the machine may reboot, so this Claude process will be killed and later resumed with claude --resume. Leave everything running for now. Write a restore note to $notes_dir/$1.md. Its first line must be exactly \"restore: needed\" or \"restore: nothing\". After the restart you will be told to follow the note, and the user wants whatever is running or scheduled now to be running again without being asked, so write steps you can carry out on your own. List what this session has running or scheduled and the exact step that re-creates each: background shells and monitors, CronCreate jobs (check CronList), loops and scheduled wakeups, port-forwards, tmux sessions on a private socket. For each one give the command or prompt, the directory it ran in and what it is for. List any half-finished step separately: those are reported after the restart, not redone. /tmp will be wiped: if a step runs a script or reads a config under /tmp (your scratchpad included), copy just that file into $files_dir/$1/ and name the copy in the step. Do not copy logs, outputs or whole directories. Then answer in one line."
}

note_verdict() { # session id -> needed | nothing, from the note's first line
    local first
    first=$(head -n1 "$notes_dir/$1.md" | tr -d '\r' | tr '[:upper:]' '[:lower:]')
    case $first in
    "restore: nothing"*) echo nothing ;;
    *) echo needed ;;
    esac
}

# Asks every session for its note and waits for the notes. Leaves s_note as
# needed | nothing | none, and for none s_note_why.
declare -A s_note=() s_note_why=()
ask_for_notes() {
    local -A state=() reason=()
    local pid sid at why open told=0 interrupted=0 started=$SECONDS
    for pid in "${claude_pids[@]}"; do
        state[$pid]=pending reason[$pid]=""
        s_note[$pid]=none s_note_why[$pid]="not asked (--no-ask)"
        if [[ ${s_sid[$pid]} == "${CLAUDE_CODE_SESSION_ID:-}" ]]; then
            state[$pid]=skip
            s_note_why[$pid]="it ran this script"
        fi
    done
    if ((!ask)); then
        return 0
    fi
    # Ctrl-C also kills whatever check is running, so nothing in the loop may
    # end the script, and nothing more is typed once it arrives.
    trap 'interrupted=1' INT
    set +e
    while :; do
        open=0
        for pid in "${claude_pids[@]}"; do
            if ((interrupted)); then
                break
            fi
            sid=${s_sid[$pid]} at=$(where "${s_pane[$pid]}")
            case ${state[$pid]} in
            pending)
                why=$(can_type "$pid")
                if [[ $why == ok ]]; then
                    "${tmux[@]}" send-keys -t "${p_id[${s_pane[$pid]}]}" -l -- "$(note_prompt "$sid")"
                    sleep "$type_settle_s"
                    "${tmux[@]}" send-keys -t "${p_id[${s_pane[$pid]}]}" Enter
                    state[$pid]=asked
                    echo "asked    $at ${s_name[$pid]}"
                elif [[ -n $why && $why != "${reason[$pid]}" ]]; then
                    reason[$pid]=$why
                    echo "waiting  $at ${s_name[$pid]}: $why"
                fi
                open=1
                ;;
            asked)
                # Its turn is over once it is at the prompt box again; a
                # dialog in the way (a permission prompt for the note) is
                # worth saying, since only you can answer it.
                why=$(can_type "$pid")
                if [[ -s $notes_dir/$sid.md && -n $why && $why != busy && $why != waiting* ]]; then
                    state[$pid]=noted
                    s_note[$pid]=$(note_verdict "$sid")
                    echo "noted    $at ${s_name[$pid]}: restore ${s_note[$pid]}"
                else
                    if [[ $why == waiting* && $why != "${reason[$pid]}" ]]; then
                        reason[$pid]=$why
                        echo "waiting  $at ${s_name[$pid]}: $why"
                    fi
                    open=1
                fi
                ;;
            esac
        done
        if ((!open || interrupted || SECONDS - started >= note_wait_s)); then
            break
        fi
        if ((!told)); then
            told=1
            echo "Waiting up to ${note_wait_s}s for the notes; Ctrl-C saves without the ones still missing."
        fi
        sleep "$poll_s"
    done
    set -e
    trap - INT
    for pid in "${claude_pids[@]}"; do
        sid=${s_sid[$pid]}
        case ${state[$pid]} in
        pending) s_note_why[$pid]="not asked: ${reason[$pid]:-the wait ended first}" ;;
        asked)
            if [[ -s $notes_dir/$sid.md ]]; then
                s_note[$pid]=$(note_verdict "$sid")
            else
                s_note_why[$pid]="asked, but no note after $((SECONDS - started))s; look at its tab"
            fi
            ;;
        esac
    done
}

warnings=()
collect_warnings() {
    local n pid entry
    for n in "${!p_id[@]}"; do
        if [[ ${p_kind[n]} == other ]]; then
            warnings+=("$(where "$n") was running: ${p_what[n]} (in $(tilde "${p_path[n]}")). It comes back as an empty shell there.")
        fi
    done
    for pid in "${claude_pids[@]}"; do
        if [[ -z ${s_transcript[$pid]} ]]; then
            warnings+=("$(where "${s_pane[$pid]}") ${s_name[$pid]} has no saved conversation yet, so it comes back as a new session.")
        fi
        if ((ask)) && [[ ${s_note[$pid]} == none && -n ${s_transcript[$pid]} ]]; then
            warnings+=("$(where "${s_pane[$pid]}") ${s_name[$pid]} wrote no restore note (${s_note_why[$pid]}). It is resumed, but nothing it had running is restarted.")
        fi
        if [[ -n ${s_dropped[$pid]} ]]; then
            warnings+=("$(where "${s_pane[$pid]}") ${s_name[$pid]} was launched with \"${s_dropped[$pid]}\", which is not carried over.")
        fi
    done
    if ((!ask && ${#claude_pids[@]} > 0)); then
        warnings+=("No session was asked for a restore note (--no-ask). Each is resumed, but nothing it had running is restarted.")
    fi
    if ((${#unplaced[@]} > 0)); then
        entry=$(printf '%s; ' "${unplaced[@]}")
        warnings+=("Not saved, since they are not in a pane of this tmux server: ${entry%; }.")
    fi
}

# The command line for restore.sh that brings a session back.
claude_call() { # claude pid
    local pid=$1 sid=- restore=no word
    local -a flags=()
    if [[ -n ${s_transcript[$pid]} ]]; then
        sid=${s_sid[$pid]}
    fi
    if [[ ${s_note[$pid]} == needed ]]; then
        restore=yes
    fi
    IFS=$us read -ra flags <<<"${s_flags[$pid]}" || true
    printf '%s %s' "$sid" "$restore"
    for word in "${flags[@]}"; do
        printf ' %s' "$(sq "$word")"
    done
}

# shellcheck disable=SC2016
write_restore_script() {
    local out=$out_dir/restore.sh n pid first_of_window dir name word line tmux_words="" session_words="" how
    how=$(sq "$out_dir/restore.sh")
    for word in "${tmux[@]}"; do
        tmux_words+="${tmux_words:+ }$(sq "$word")"
    done
    for pid in "${claude_pids[@]}"; do
        session_words+="${session_words:+ }${s_sid[$pid]}"
    done
    {
        cat <<EOF
#!/usr/bin/env bash
# Written by save-tmux-claudes on $(date '+%Y-%m-%d %H:%M %Z') on $(uname -n).
# Recreates the tmux sessions, windows and panes that were running then and
# resumes the Claude Code session that was in each. Run it once, from a shell,
# after tmux was restarted or the machine rebooted:
#   $how
# It refuses to run while one of those Claude sessions is still alive, since
# resuming it would put two processes on one conversation; --force skips that
# check.
set -euo pipefail
shopt -s nullglob

tmux=($tmux_words)
dir=$(sq "$out_dir")
registry_dir=$(sq "$registry_dir")
pins_dir=$(sq "$pins_dir")
# The gap between Claude launches, and how long a new pane's shell gets to
# draw its prompt before the command is typed anyway.
launch_stagger_s=$launch_stagger_s
shell_ready_s=$shell_ready_s

session_ids=($session_words)
EOF
        cat <<'EOF'

force=0
if [[ ${1:-} == --force ]]; then
    force=1
fi

sq() { # one word, quoted for a shell only when it needs it
    if [[ $1 =~ ^[A-Za-z0-9_./:=@%+,-]+$ ]]; then
        printf '%s' "$1"
    else
        printf "'%s'" "${1//\'/\'\\\'\'}"
    fi
}

still_running() { # session id: whether a live Claude process has it
    local sid=$1 f pid start stat
    for f in "$registry_dir"/*.json; do
        grep -q -F "\"sessionId\":\"$sid\"" "$f" 2>/dev/null || continue
        pid=${f##*/}
        pid=${pid%.json}
        kill -0 "$pid" 2>/dev/null || continue
        # A pid recycled since the registry file was written is not the session.
        start=$(sed -n 's/.*"procStart":"\([0-9]*\)".*/\1/p' "$f")
        if [[ -n $start && -r /proc/$pid/stat ]]; then
            stat=$(<"/proc/$pid/stat")
            stat=${stat##*) }
            # shellcheck disable=SC2086
            set -- $stat
            [[ ${20:-} == "$start" ]] || continue
        fi
        return 0
    done
    return 1
}

live=()
for sid in "${session_ids[@]}"; do
    if still_running "$sid"; then
        live+=("$sid")
    fi
done
if ((${#live[@]} > 0 && !force)); then
    echo "These Claude sessions are still running, so nothing was restored:" >&2
    printf '  %s\n' "${live[@]}" >&2
    echo "Run this after tmux was restarted, or pass --force." >&2
    exit 1
fi

declare -A fresh=() existed=()
active_windows=() active_panes=()
pane=""
first=""

# Opens a window, as the first one of a new tmux session when the session is
# not there yet, and sets $pane to its pane. A session that already exists
# gets the window after the ones it has.
new_window() { # session, index, width, height, directory, name ("" for tmux's automatic one), [command]
    local session=$1 index=$2 width=$3 height=$4 directory=$5 name=$6
    local -a args=(-d -P -F '#{pane_id}') command=()
    if [[ ! -d $directory ]]; then
        echo "$session:$index: $directory is gone, using $HOME" >&2
        directory=$HOME
    fi
    args+=(-c "$directory")
    if [[ -n $name ]]; then
        args+=(-n "$name")
    fi
    if (($# > 6)); then
        command=("$7")
    fi
    if [[ -z ${fresh[$session]:-}${existed[$session]:-} ]]; then
        if "${tmux[@]}" has-session -t "=$session" 2>/dev/null; then
            existed[$session]=1
        else
            fresh[$session]=1
            pane=$("${tmux[@]}" new-session "${args[@]}" -s "$session" -x "$width" -y "$height" "${command[@]}")
            # A new session puts its first window at base-index.
            "${tmux[@]}" move-window -d -s "$("${tmux[@]}" display-message -p -t "$pane" '#{window_id}')" \
                -t "=$session:$index" 2>/dev/null || true
            return 0
        fi
    fi
    if [[ -n ${fresh[$session]:-} ]] &&
        pane=$("${tmux[@]}" new-window "${args[@]}" -t "=$session:$index" "${command[@]}" 2>/dev/null); then
        return 0
    fi
    pane=$("${tmux[@]}" new-window "${args[@]}" -t "=$session:" "${command[@]}")
}

split_pane() { # first pane of the window, directory, [command]; sets $pane
    local directory=$2
    local -a command=()
    if [[ ! -d $directory ]]; then
        directory=$HOME
    fi
    if (($# > 2)); then
        command=("$3")
    fi
    pane=$("${tmux[@]}" split-window -d -P -F '#{pane_id}' -t "$1" -c "$directory" "${command[@]}")
    # Keeps every pane big enough to split again; the saved layout comes last.
    "${tmux[@]}" select-layout -t "$1" tiled >/dev/null
}

layout() { # a pane of the window, the saved layout
    "${tmux[@]}" select-layout -t "$1" "$2" >/dev/null 2>&1 ||
        echo "could not apply the saved pane layout to the window of pane $1" >&2
}

type_command() { # pane, command line
    local tries=$((shell_ready_s * 5))
    while ((tries > 0)) && [[ -z $("${tmux[@]}" capture-pane -p -t "$1" | tr -d '[:space:]') ]]; do
        sleep 0.2
        tries=$((tries - 1))
    done
    "${tmux[@]}" send-keys -t "$1" -l -- "$2"
    "${tmux[@]}" send-keys -t "$1" Enter
}

back_prompt() { # session id -> what a resumed session with something to restore is told
    # save-tmux-claudes knows its own prompts by how this one starts.
    printf '%s' "save-tmux-claudes, the script the user ran before the restart, typed this: you are back. tmux was restarted, maybe by a reboot, and this process is your session, resumed with claude --resume $1. It is the only copy of the session, so that command line in ps is you. Read $dir/notes/$1.md, the restore note you wrote before the restart, and start again what it says was running, without asking first: the user wants it back as it was. Check each thing before you start it and leave alone what is already running, since cron jobs can come back with the session. Do not redo half-finished steps; report them. Then say what you restarted, what was already running and what you could not restart."
}

# The command line that brings a session back: its launch flags, --resume,
# and for a session with something to restore the prompt that says so.
claude_command() { # session id ("-" for a new session), restore (yes|no), launch flag...
    local sid=$1 restore=$2 line=claude word
    shift 2
    for word in "$@"; do
        line+=" $(sq "$word")"
    done
    if [[ $sid != - ]]; then
        line+=" --resume $sid"
    fi
    if [[ $restore == yes ]]; then
        line+=" $(sq "$(back_prompt "$sid")")"
    fi
    printf '%s' "$line"
}

# Types the claude_command for these arguments into $pane's shell. "command"
# skips a shell alias for claude: the launch flags already hold what an alias
# added when the session was first started.
resume_in_shell() {
    type_command "$pane" "command $(claude_command "$@")"
    sleep "$launch_stagger_s"
}

pin() { # session id, jj workspace root: puts a /workspace pin back if it went missing
    if [[ ! -e $pins_dir/$1 ]]; then
        mkdir -p "$pins_dir"
        printf '%s\n' "$2" >"$pins_dir/$1"
    fi
}
EOF

        first_of_window=""
        for n in "${!p_id[@]}"; do
            pid=${p_claude[n]}
            dir=${p_path[n]}
            line=${p_kind[n]}
            if [[ -n $pid ]]; then
                dir=${s_cwd[$pid]}
                line="claude ${s_name[$pid]} ${s_model[$pid]} restore:${s_note[$pid]}"
            elif [[ ${p_kind[n]} == other ]]; then
                line="was running: ${p_what[n]}"
            fi
            printf '\n# %s  %s\n' "$(where "$n")" "${line//$'\n'/ }"
            if [[ "${p_session[n]}:${p_windex[n]}" != "$first_of_window" ]]; then
                first_of_window="${p_session[n]}:${p_windex[n]}"
                name=""
                if [[ ${p_auto[n]} != 1 ]]; then
                    name=${p_wname[n]}
                fi
                printf 'new_window %s %s %s %s %s %s' "$(sq "${p_session[n]}")" "${p_windex[n]}" \
                    "${p_width[n]}" "${p_height[n]}" "$(sq "$dir")" "$(sq "$name")"
                if [[ -n $pid ]] && ((p_direct[n])); then
                    printf ' "$(claude_command %s)"' "$(claude_call "$pid")"
                fi
                printf '\nfirst=$pane\n'
                if ((p_wactive[n])); then
                    printf 'active_windows+=("$first")\n'
                fi
            else
                printf 'split_pane "$first" %s' "$(sq "$dir")"
                if [[ -n $pid ]] && ((p_direct[n])); then
                    printf ' "$(claude_command %s)"' "$(claude_call "$pid")"
                fi
                printf '\n'
            fi
            if [[ -n $pid ]] && ((!p_direct[n])); then
                printf 'resume_in_shell %s\n' "$(claude_call "$pid")"
            fi
            if [[ -n $pid && -n ${s_pin[$pid]} ]]; then
                printf 'pin %s %s\n' "${s_sid[$pid]}" "$(sq "${s_pin[$pid]}")"
            fi
            if ((p_wpanes[n] > 1 && p_active[n])); then
                printf 'active_panes+=("$pane")\n'
            fi
            if ((p_wpanes[n] > 1)) && [[ "${p_session[n + 1]:-}:${p_windex[n + 1]:-}" != "$first_of_window" ]]; then
                printf 'layout "$first" %s\n' "$(sq "${p_layout[n]}")"
            fi
        done

        cat <<'EOF'

for pane in "${active_panes[@]}"; do
    "${tmux[@]}" select-pane -t "$pane"
done
for pane in "${active_windows[@]}"; do
    "${tmux[@]}" select-window -t "$pane"
done

echo "Restored tmux sessions: ${!fresh[*]} ${!existed[*]}"
for session in "${!existed[@]}"; do
    echo "tmux session $session was already there, so its restored windows come after the ones it had."
done
EOF
        printf '\ncat <<%s\n' "'END_OF_NOTES'"
        local asked=0
        for pid in "${claude_pids[@]}"; do
            if [[ ${s_note[$pid]} == needed ]]; then
                if ((!asked)); then
                    echo "Asked to restart what they had running (each one's note is in $out_dir/notes):"
                    asked=1
                fi
                echo "  $(where "${s_pane[$pid]}") ${s_name[$pid]}"
            fi
        done
        if ((${#warnings[@]} > 0)); then
            echo "Not restored:"
            printf '  %s\n' "${warnings[@]}"
        fi
        printf 'END_OF_NOTES\n'
        printf 'echo "Attach with: %s attach -t %s"\n' "${tmux[*]}" "$(sq "${p_session[0]}")"
    } >"$out"
    chmod +x "$out"
}

report() {
    local n pid at kind name id model dir note row w_at=4 w_name=4 w_model=5 w_dir=3
    local -a rows=()
    for n in "${!p_id[@]}"; do
        pid=${p_claude[n]}
        at=$(where "$n")
        kind=${p_kind[n]} name="" id="" model="" note=""
        dir=$(tilde "${p_path[n]}")
        if [[ -n $pid ]]; then
            name=${s_name[$pid]} id=${s_sid[$pid]:0:8} model=${s_model[$pid]#claude-}
            dir=$(tilde "${s_cwd[$pid]}")
            if [[ -n ${s_pin[$pid]} ]]; then
                dir="${s_pin[$pid]##*/} (pinned)"
            fi
            note=${s_note[$pid]}
        elif [[ $kind == other ]]; then
            name=${p_what[n]:0:40}
        fi
        rows+=("$at$us$kind$us$name$us$id$us$model$us$dir$us$note")
        w_at=$((${#at} > w_at ? ${#at} : w_at))
        w_name=$((${#name} > w_name ? ${#name} : w_name))
        w_model=$((${#model} > w_model ? ${#model} : w_model))
        w_dir=$((${#dir} > w_dir ? ${#dir} : w_dir))
    done
    printf '%-*s  %-6s  %-*s  %-8s  %-*s  %-*s  %s\n' "$w_at" tmux what "$w_name" name session \
        "$w_model" model "$w_dir" dir restore
    for row in "${rows[@]}"; do
        IFS=$us read -r at kind name id model dir note <<<"$row"
        printf '%-*s  %-6s  %-*s  %-8s  %-*s  %-*s  %s\n' "$w_at" "$at" "$kind" "$w_name" "$name" "$id" \
            "$w_model" "$model" "$w_dir" "$dir" "$note"
    done
    if ((${#warnings[@]} > 0)); then
        printf '\nWill not come back as it is now:\n'
        printf '  %s\n' "${warnings[@]}"
    fi
    printf '\nSaved to %s\n' "$(tilde "$out_dir")"
    printf 'After tmux is restarted, or after a reboot, run: %s\n' "$(tilde "$out_dir/restore.sh")"
}

ask=1
socket=""
out_dir=""
while (($# > 0)); do
    case $1 in
    --no-ask) ask=0 ;;
    --wait)
        note_wait_s=${2:?--wait needs a number of seconds}
        shift
        ;;
    -L)
        socket=${2:?-L needs a socket name}
        shift
        ;;
    -o)
        out_dir=${2:?-o needs a directory}
        shift
        ;;
    -h | --help)
        usage
        exit 0
        ;;
    *)
        usage >&2
        exit 2
        ;;
    esac
    shift
done

[[ $note_wait_s =~ ^[0-9]+$ ]] || die "--wait takes a whole number of seconds, not \"$note_wait_s\""

tmux=(tmux)
if [[ -n $socket ]]; then
    tmux+=(-L "$socket")
fi
"${tmux[@]}" list-sessions >/dev/null 2>&1 || die "no tmux server is running${socket:+ on socket $socket}"

if [[ -z $out_dir ]]; then
    out_dir=$HOME/restore-session-$(date +%Y%m%d-%H%M%S)
fi
notes_dir=$out_dir/notes
files_dir=$out_dir/files

load_processes
load_own_processes
load_panes
load_sessions
for n in "${!p_id[@]}"; do
    if [[ -n ${p_claude[n]} ]]; then
        claude_pids+=("${p_claude[n]}")
        describe_session "${p_claude[n]}"
    else
        describe_other_pane "$n"
    fi
done

mkdir -p "$notes_dir" "$files_dir"
ask_for_notes
collect_warnings
write_restore_script
report | tee "$out_dir/report.txt"
