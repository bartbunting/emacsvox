#!/bin/sh
set -eu

if [ "$#" -ne 2 ]; then
    echo "usage: $0 OMNIVOX_RUNTIME_DIR OMNIVOX_RELEASE_DIR" >&2
    exit 2
fi

runtime_root=$1
release_root=$2
current=$(readlink -f -- "$runtime_root/current")
versions_root=$(readlink -f -- "$runtime_root/versions")
case "$current/" in
    "$versions_root"/*/) ;;
    *)
        echo "Omnivox current does not resolve below $versions_root" >&2
        exit 1
        ;;
esac

launcher=$release_root/../omnivox
if [ ! -x "$launcher" ]; then
    echo "Omnivox launcher is not executable: $launcher" >&2
    exit 1
fi

windows_runtime_path=$(sed -n '1p' "$current/windows-runtime.path")
windows_runtime=$(wslpath -u "$windows_runtime_path")
windows_program=$windows_runtime/omnivox.exe
if [ ! -x "$windows_program" ]; then
    echo "Windows-local Omnivox is not executable: $windows_program" >&2
    exit 1
fi
espeak_data_path=$(sed -n '1p' "$current/espeak-ng-data.path")
espeak_cache=$(wslpath -u "$espeak_data_path")/omnivox-espeak-voices-v1.json

windows_temp_path=$(
    powershell.exe -NoProfile -NonInteractive -Command \
        '[IO.Path]::GetTempPath()' | tr -d '\r'
)
windows_temp=$(wslpath -u "$windows_temp_path")
smoke_directory=$(mktemp -d "$windows_temp/emacsvox-omnivox-live.XXXXXX")
log_directory=$(mktemp -d)
cleanup()
{
    find "$smoke_directory" -mindepth 1 -maxdepth 1 -type f -delete
    rmdir "$smoke_directory"
    find "$log_directory" -mindepth 1 -maxdepth 1 -type f -delete
    rmdir "$log_directory"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM

# Ignore personal helper registrations and saved engine disablement in probes.
OMNIVOX_CONFIG_DIR=$(wslpath -w "$smoke_directory")
export OMNIVOX_CONFIG_DIR
unset OMNIVOX_CLARUS_HELPER

run_staged()
{
    env -u OMNIVOX_FLITE_HELPER -u OMNIVOX_FLITE_VOICES \
        -u OMNIVOX_RUTTS_HELPER \
        -u OMNIVOX_TGSPEECHBOX_HELPER -u OMNIVOX_TGSPEECHBOX_DATA \
        -u OMNIVOX_TGSPEECHBOX_SAMPLE_RATE \
        -u OMNIVOX_PIPER_HELPER -u OMNIVOX_PIPER_MODEL \
        -u OMNIVOX_PIPER_ESPEAK_DATA \
        OMNIVOX_PROGRAM="$windows_program" \
        OMNIVOX_LOG_DIRECTORY="$log_directory" \
        ESPEAK_NG_DATA="$espeak_data_path" \
        "$launcher" "$@"
}

run_staged_tgspeechbox()
{
    sample_rate=$1
    shift
    env -u OMNIVOX_FLITE_HELPER -u OMNIVOX_FLITE_VOICES \
        -u OMNIVOX_RUTTS_HELPER \
        -u OMNIVOX_TGSPEECHBOX_HELPER -u OMNIVOX_TGSPEECHBOX_DATA \
        -u OMNIVOX_PIPER_HELPER -u OMNIVOX_PIPER_MODEL \
        -u OMNIVOX_PIPER_ESPEAK_DATA \
        OMNIVOX_TGSPEECHBOX_SAMPLE_RATE="$sample_rate" \
        OMNIVOX_PROGRAM="$windows_program" \
        OMNIVOX_LOG_DIRECTORY="$log_directory" \
        ESPEAK_NG_DATA="$espeak_data_path" \
        "$launcher" "$@"
}

run_staged_piper()
{
    piper_model=$1
    shift
    env -u OMNIVOX_FLITE_HELPER -u OMNIVOX_FLITE_VOICES \
        -u OMNIVOX_RUTTS_HELPER \
        -u OMNIVOX_TGSPEECHBOX_HELPER -u OMNIVOX_TGSPEECHBOX_DATA \
        -u OMNIVOX_TGSPEECHBOX_SAMPLE_RATE \
        -u OMNIVOX_PIPER_HELPER -u OMNIVOX_PIPER_ESPEAK_DATA \
        OMNIVOX_PIPER_MODEL="$piper_model" \
        OMNIVOX_PROGRAM="$windows_program" \
        OMNIVOX_LOG_DIRECTORY="$log_directory" \
        ESPEAK_NG_DATA="$espeak_data_path" \
        "$launcher" "$@"
}

espeak_voices=$(run_staged --engine espeak --list-voices-alist)
if ! printf '%s\n' "$espeak_voices" |
    grep -Fq '("espeak:gmw\\en-US" "English (America)" "en-us" "Compact")'; then
    echo "Staged eSpeak did not report its default English voice" >&2
    exit 1
fi
if [ ! -f "$espeak_cache" ] || [ "$(wc -c < "$espeak_cache")" -gt 1048576 ]; then
    echo "Staged eSpeak did not create a bounded voice cache: $espeak_cache" >&2
    exit 1
fi

flite_voices=$(run_staged --engine flite --list-voices-alist)
if ! printf '%s\n' "$flite_voices" |
    grep -Fq '("cmu_us_slt" "cmu_us_slt" "en-US" "Compact")'; then
    echo "Staged Flite helper did not report cmu_us_slt" >&2
    exit 1
fi

rutts_voices=$(run_staged --engine rutts --list-voices-alist)
for voice in \
    '("male" "RuTTS Male" "ru-RU" "Compact")' \
    '("female" "RuTTS Female" "ru-RU" "Compact")'; do
    if ! printf '%s\n' "$rutts_voices" | grep -Fq "$voice"; then
        echo "Staged RuTTS helper did not report $voice" >&2
        exit 1
    fi
done

flite_wav=$smoke_directory/flite.wav
rutts_wav=$smoke_directory/rutts.wav
# Keep one argument per file, including spaces in the Windows temp path.
set -- "$flite_wav" "$rutts_wav"
run_staged --engine flite --dump-wav cmu_us_slt \
    "$(wslpath -w "$flite_wav")" "Flite is ready." >/dev/null
run_staged --engine rutts --dump-wav male \
    "$(wslpath -w "$rutts_wav")" "Привет, мир!" >/dev/null

live_clarus_voice=not-included
if grep -Eq '^clarus_companion=(local-development-build|local-omnivox-build)$' "$current/PROVENANCE"; then
    live_clarus_voice=en-us:adult-male-1
    clarus_voices=$(run_staged --engine clarus --list-voices-alist)
    for voice in "$live_clarus_voice" ja-jp:adult-female-1; do
        if ! printf '%s\n' "$clarus_voices" | grep -Fq "\"$voice\""; then
            echo "Staged Clarus helper did not report $voice" >&2
            exit 1
        fi
    done
    clarus_wav=$smoke_directory/clarus.wav
    run_staged --engine clarus --dump-wav "$live_clarus_voice" \
        "$(wslpath -w "$clarus_wav")" "Clarus is ready." >/dev/null
    set -- "$@" "$clarus_wav"
fi

live_english_helpers=not-included
if grep -Fxq 'english_helpers=local-omnivox-build' "$current/PROVENANCE"; then
    for engine in keynote klatter glottis; do
        case "$engine" in
            glottis) voice=female ;;
            *) voice=en-us ;;
        esac
        voices=$(run_staged --engine "$engine" --list-voices-alist)
        if ! printf '%s\n' "$voices" | grep -Fq "\"$voice\""; then
            echo "Staged $engine helper did not report $voice" >&2
            exit 1
        fi
        wav=$smoke_directory/$engine.wav
        run_staged --engine "$engine" --dump-wav "$voice" \
            "$(wslpath -w "$wav")" "The quick brown fox jumps over a log." >/dev/null
        set -- "$@" "$wav"
    done
    live_english_helpers=keynote,klatter,glottis
fi

tgspeechbox_companion_state=$(
    sed -n 's/^tgspeechbox_companion=//p' "$current/PROVENANCE"
)
case "$tgspeechbox_companion_state" in
    local-omnivox-build | local-omnivox-experimental-build)
        for sample_rate in 44100 22050; do
            tgspeechbox_voices=$(
                run_staged_tgspeechbox "$sample_rate" \
                    --engine tgspeechbox --list-voices-alist
            )
            for voice in \
                '("en-us/beth" "TGSpeechBox Beth (en-us)" "en-us" "Compact")' \
                '("en-us/bobby" "TGSpeechBox Bobby (en-us)" "en-us" "Compact")'; do
                if ! printf '%s\n' "$tgspeechbox_voices" | grep -Fq "$voice"; then
                    echo "Staged TGSpeechBox helper at $sample_rate Hz did not report $voice" >&2
                    exit 1
                fi
            done
            tgspeechbox_wav=$smoke_directory/tgspeechbox-$sample_rate.wav
            run_staged_tgspeechbox "$sample_rate" \
                --engine tgspeechbox --dump-wav en-us/beth \
                "$(wslpath -w "$tgspeechbox_wav")" \
                "TG Speech Box is ready." >/dev/null
            set -- "$@" "$tgspeechbox_wav"
        done
        live_tgspeechbox_voice=en-us/beth
        live_tgspeechbox_sample_rates=44100,22050
        ;;
    not-included)
        live_tgspeechbox_voice=not-included
        live_tgspeechbox_sample_rates=not-included
        ;;
    *)
        echo "Unknown TGSpeechBox companion state: $tgspeechbox_companion_state" >&2
        exit 1
        ;;
esac

piper_companion_state=$(
    sed -n 's/^piper_companion=//p' "$current/PROVENANCE"
)
piper_model_state=$(sed -n 's/^piper_model=//p' "$current/PROVENANCE")
case "$piper_companion_state:$piper_model_state" in
    official-omnivox-release:external-user-supplied-windows-cache | \
    github-actions-native-development-build:external-user-supplied-windows-cache)
        piper_model=$(sed -n '1p' "$current/piper-model.path")
        piper_model_file=$(wslpath -u "$piper_model")
        piper_voice_name=${piper_model_file##*/}
        piper_voice="piper:${piper_voice_name%.onnx}"
        piper_voices=$(run_staged_piper "$piper_model" \
            --engine piper --list-voices-alist)
        if ! printf '%s\n' "$piper_voices" | \
            grep -Fq "(\"$piper_voice\""; then
            echo "Staged Piper helper did not report $piper_voice" >&2
            exit 1
        fi
        piper_wav=$smoke_directory/piper.wav
        run_staged_piper "$piper_model" --engine piper --dump-wav \
            "$piper_voice" "$(wslpath -w "$piper_wav")" \
            "Piper is ready." >/dev/null
        set -- "$@" "$piper_wav"
        live_piper_voice=$piper_voice
        ;;
    official-omnivox-release:external-user-supplied-not-configured)
        live_piper_voice=not-configured
        ;;
    not-included:not-included)
        live_piper_voice=not-included
        ;;
    *)
        echo "Unsupported live Piper state: $piper_companion_state:$piper_model_state" >&2
        exit 1
        ;;
esac

for wav in "$@"; do
    if [ ! -f "$wav" ] || [ "$(wc -c < "$wav")" -le 44 ] ||
       [ "$(dd if="$wav" bs=1 count=4 2>/dev/null)" != RIFF ]; then
        echo "Staged companion did not create valid WAV output: $wav" >&2
        exit 1
    fi
done

printf '%s\n' \
    "live_espeak_cache=$espeak_cache" \
    'live_flite_voice=cmu_us_slt' \
    'live_rutts_voices=male,female' \
    "live_clarus_voice=$live_clarus_voice" \
    "live_english_helpers=$live_english_helpers" \
    "live_tgspeechbox_voice=$live_tgspeechbox_voice" \
    "live_tgspeechbox_sample_rates=$live_tgspeechbox_sample_rates" \
    "live_piper_voice=$live_piper_voice" \
    "live_runtime=$windows_runtime"
