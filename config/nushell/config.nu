$env.config.buffer_editor = "vim"
$env.config.show_banner = false

$env.config.table.mode = "compact"
$env.config.filesize.unit = 'binary'

$env.config.history = {
  file_format: sqlite
  max_size: 1_000_000
  sync_on_enter: true
  isolation: true
}

# # naive shebang parsing on windows
# def run-external [...args] {
#   let cmd_in = $in
#   mut final_args = $args
#   let file = ($args | first | into string)
#   if ($file | str contains "/") and ($file | path exists) and (($file | path type) == "file") {
#     let shebang = (open --raw $file | lines | first)
#     if ($shebang != null) and ($shebang | str starts-with "#!") {
#       mut parsed = ($shebang | str replace "#!" "" | str trim | split row " ")
#       if $parsed.0 == '/usr/bin/env' {
#         $parsed = $parsed | skip 1
#       } else {
#         let executable = ( $parsed.0 | split row "/" | last)
#         $parsed = $parsed | update 0 $executable
#       }
#       $final_args = $parsed ++ $args
#     }
#   }
#   if $cmd_in != null {
#     $cmd_in | %run-external ...$final_args
#   } else {
#     %run-external ...$final_args
#   }
# }

export-env {
    load-env {
        EDITOR: "vim"
        VISUAL: "vim"
        PAGER: "less"
        LESS: "-FRXM"
        RIPGREP_CONFIG_PATH: $"($env.HOME)/.ripgreprc"
    }
}

# prompt {{{1
$env.PROMPT_COMMAND = {||
    let dir = (home_abbrev)

    let segments = [
      $"(ansi green_bold)($dir)(ansi reset)",
      (git_segment)
    ]

    ($segments | str join (char space)) + "\n"
}

$env.PROMPT_INDICATOR = "λ "

# Always keep right prompt. Set it to "" to discard.
$env.TRANSIENT_PROMPT_COMMAND_RIGHT = null
$env.PROMPT_COMMAND_RIGHT = {||
    # create a right prompt in magenta with green separators and am/pm underlined
    let colors: record<date: string, separator: string, ampm: string, fail: string> = if (config use-colors) {
        {date: (ansi magenta), separator: (ansi green), ampm: (ansi magenta_underline), fail: (ansi red_bold)}
    } else {
        {date: '', separator: '', ampm: '', fail: ''}
    }

    let time_segment = $"(ansi reset)($colors.date)(date now | format date "%H:%M:%S")"

    let last_exit_code = if ($env.LAST_EXIT_CODE != 0) {([
        $colors.fail
        $env.LAST_EXIT_CODE
    ] | str join)
    } else { "" }

    let duration_segment = do {
      let duration_secs = ($env.CMD_DURATION_MS | into int) / 1000
      if ($duration_secs >= 5) {
        $"(ansi yellow_bold)($duration_secs | math round | into string | append "sec" | str join | into duration) "
      } else {
        ""
      }
    }

    ([$last_exit_code, $duration_segment, $time_segment] | str join (char space))
}

def home_abbrev [] {
  let os_name = $nu.os-info.name

  let is_home_in_path = ($env.PWD | str starts-with $nu.home-dir)
  if $is_home_in_path {
    if ($os_name =~ "windows") {
      let home = ($nu.home-dir | str replace -ar '\\' '/')
      let pwd = ($env.PWD | str replace -ar '\\' '/')
      $pwd | str replace $home '~'
    } else {
      $env.PWD | str replace $nu.home-dir '~'
    }
  } else {
    if ($os_name =~ "windows") {
      # remove the C: from the path
      $env.PWD | str replace -ar '\\' '/' | str substring 2..
    } else {
      $env.PWD
    }
  }
}

def git_segment [] {
  let gs = (gstat --no-tag)
  let branch_name = ($gs | get branch)

  if $branch_name == "no_branch" {
    return ""
  } else {
    $"(ansi purple)(char -u e0a0) ($branch_name)(ansi reset)"
  }
}

# }}}

if ($nu.os-info.name == "windows") { # {{{ 1
# MSVC {{{2
let MSVC_BASE = $"($env.HOME)/portable-msvc/msvc/"

# Visual C++ / Windows SDK versions (adjust if needed)
let VCTOOLS_VERSION = "14.51.36231"
let WINDOWS_SDK_VERSION = "10.0.28000.0"

export-env {
  load-env {
    VSCMD_ARG_HOST_ARCH: "x64"
    VSCMD_ARG_TGT_ARCH: "x64"
    VCToolsVersion: $VCTOOLS_VERSION
    WindowsSDKVersion: $WINDOWS_SDK_VERSION
    VCToolsInstallDir: $"($MSVC_BASE)VC/Tools/MSVC/($VCTOOLS_VERSION)/"
    WindowsSdkBinPath: $"($MSVC_BASE)Windows Kits/10/bin/"
    INCLUDE: $"($MSVC_BASE)VC/Tools/MSVC/($VCTOOLS_VERSION)/include;($MSVC_BASE)Windows Kits/10/Include/($WINDOWS_SDK_VERSION)/ucrt;($MSVC_BASE)Windows Kits/10/Include/($WINDOWS_SDK_VERSION)/shared;($MSVC_BASE)Windows Kits/10/Include/($WINDOWS_SDK_VERSION)/um;($MSVC_BASE)Windows Kits/10/Include/($WINDOWS_SDK_VERSION)/winrt;($MSVC_BASE)Windows Kits/10/Include/($WINDOWS_SDK_VERSION)/cppwinrt"
    LIB: $"($MSVC_BASE)VC/Tools/MSVC/($VCTOOLS_VERSION)/lib/x64;($MSVC_BASE)Windows Kits/10/Lib/($WINDOWS_SDK_VERSION)/ucrt/x64;($MSVC_BASE)Windows Kits/10/Lib/($WINDOWS_SDK_VERSION)/um/x64"
  }
}
$env.path ++= [$"($MSVC_BASE)VC/Tools/MSVC/($VCTOOLS_VERSION)/bin/Hostx64/x64" $"($MSVC_BASE)Windows Kits/10/bin/($WINDOWS_SDK_VERSION)/x64" $"($MSVC_BASE)Windows Kits/10/bin/($WINDOWS_SDK_VERSION)/x64/ucrt"]
# }}}
# LLVM {{{2
# let MINGW_ARCH = "x86_64-w64-mingw32"
# export-env {
#   load-env {
#     EXE: ".exe"
#     MINGW_ARCH: "x86_64-w64-mingw32"
#     PKG_CONFIG_PATH: [$"($env.HOME)/sdl/($MINGW_ARCH)/lib/pkgconfig"]
#   }
# }

# $env.PATH ++= [$"($env.HOME)/llvm-mingw/bin", $"($env.HOME)/sdl/($env.MINGW_ARCH)/bin"]
# }}}
} # }}}

# alias {{{1
alias l = eza --group-directories-first -blF --icons=auto
alias ll = eza --long
alias vr = gvim-remote
alias ols = python ~/dotfiles/bin/open-livestream.py
alias ii = start
alias ytdl = yt-dlp
alias ytdln = yt-dlp --no-download-archive
alias dota-replay = uv run --script ~/dotfiles/bin/dota-replay
alias p = uv run --script
# git {{{2
alias dsf = git diff
alias g = git
alias gst = git status -sb
alias gss = git stash

alias gci = git commit
alias gcm = git commit -m
alias gca = git commit -a
alias gcf = git commit --fixup
alias gcam = git commit -a -m
alias gcan! = git commit --verbose --all --no-edit --amend

alias gp = git push
alias gpl = git pull --rebase --autostash
alias grv = git remote --verbose
alias gop = git open

alias glg = git log -n 100 --graph --pretty="format:%C(red)%h%Creset %C(yellow)%G?%Creset%C(auto)%d%Creset %s %Cgreen(%cd) %C(bold blue)<%aN>%Creset" --date=relative
alias gll = git log --pretty="format:%C(red)%h%Creset %C(yellow)%G?%Creset%C(auto)%d%Creset %s %Cgreen(%cd) %C(bold blue)<%aN>%Creset" --date=relative
alias gL = gl --stat

def gfk [] {
  let fork_url = (git remote get-url origin | awk -F '/' '{printf "git@github.com:bennyyip/%s", $NF}')
  git remote add fork $fork_url
}

alias gget = ghq get
alias glook = cd $"~/ghq/(ghq list | fzf)"
# }}}
# }}}

# commands {{{1
def zl [name?: string] { # {{{2
# Check if zellij exists
  if (which zellij | is-empty) {
    print -e "zellij not exists"
    exit 1
  }

  def _zellij_attach_or_switch [session_name: string] {
    if ($env.ZELLIJ? != null) {
      zellij pipe -p switch -- $"-s ($session_name) --layout compact"
    } else {
      zellij attach -c $session_name
    }
  }

# If session name provided as argument
  if ($name != null) {
    _zellij_attach_or_switch $name
    return
  }

# Get list of active sessions
  let sessions = (
    try {
      zellij list-sessions -n | grep -v EXITED | awk '{print $1}'
    } catch {
      ""
    }
  )

  if ($sessions != "") {
    let selected = (
      if (which fzf | is-empty) == false {
        $sessions | fzf
      } else {
        ""
      }
    )

    if ($selected != "") {
      _zellij_attach_or_switch $selected
    } else {
      _zellij_attach_or_switch "main"
    }
  }
}
# }}}
##@complete external
def --wrapped fuzzy [ # {{{2
    ...args
]: list<any> -> list<any>, table -> table, record -> record, string -> string {
    let input = $in

    match ($input | describe | str replace --regex '<.*' '') {
        "list" => {
            $input | str join "\n" | ^fzf ...$args | lines
        },
        _ => {
            $input | each {|i| $i | to json --raw}
              | str join "\n"
              | ^fzf ...$args
              | lines
              | each {$in | from json}
              | reduce {|it, acc| $acc | append $it}
        }
    }
}
# }}}
def add-magnet [ # {{{2
  type: string@"nu-complete magnet-type"
  magnet?: string
] {
  let QB_API = "http://localhost:8964/api/v2"

  let magnet = (
    if ($magnet == null or $magnet == "") {
      get-clipboard.exe
    } else {
      $magnet
    }
  )

  if not ($magnet | str starts-with "magnet:?xt=") {
    print "invalid magnet url"
    return
  }

  let cat = (
    if ($type == "Normal") {
      ""
    } else {
      $type
    }
  )

  let form = {
    urls: $magnet
    ratioLimit: 1.0
    category: $cat
    autoTMM: "true"
  }

  let resp = (http post $"($QB_API)/torrents/add" --content-type "multipart/form-data" $form)
  print $resp
}

def "nu-complete magnet-type" [] {
  ["A" "Game" "TV" "Movie" "Anime" "PhotoBook" "Normal" "Music"]
}

def qb-list [filter: string@"nu-complete qb-filter" = "downloading"] {
  # https://github.com/qbittorrent/qBittorrent/wiki/WebUI-API-(qBittorrent-4.1)#get-torrent-list
   http get $"http://localhost:8964/api/v2/torrents/info?filter=($filter)&sort=added_on&reverse=true" | select name progress
}

def "nu-complete qb-filter" [] {
  [ "all" "downloading" "seeding" "completed" "paused" "active" "inactive" "resumed" "stalled" "stalled_uploading" "stalled_downloading" "errored" ]
}

# }}}
def --env proxy [] { # {{{ 2
  let http_proxy = "http://127.0.0.1:10808"

  if $env.ALL_PROXY? == null {
    export-env {
      load-env {
        ALL_PROXY: $http_proxy
      }
    }
    echo "proxy on"
  } else {
    hide-env ALL_PROXY
    echo "proxy off"
  }
}
# }}}
def --env y [...args] { # {{{2
        let tmp = (mktemp -t "yazi-cwd.XXXXXX")
        ^yazi ...$args --cwd-file $tmp
        let cwd = (open $tmp)
        if $cwd != $env.PWD and ($cwd | path exists) {
                cd $cwd
        }
        rm -fp $tmp
}
# }}}
def m [] { # {{{2
  let file = (glob **/*.{mp4,mkv} | fuzzy)
  if not ($file | is-empty) {
    umpv ($file | first)
  }
}
def m. [] {
  let file = (glob *.{mp4,mkv} | fuzzy)
  if not ($file | is-empty) {
    umpv ($file | first)
  }
}
# }}}
def --env bm [query: string = ""] { # {{{2
  let target = (open $"($env.HOME)/.bookmarks" | fzf $"--query=($query)" -1 --prompt='cd>' | str trim)
  if ($target | str length) > 0 { cd $target }
}
# }}}
# opencc {{{2
def s2t [text?: string] {
  let input = if $text == null { $in } else { $text }
  $input | opencc -c s2hk.json
}
def t2s [text?: string] {
  let input = if $text == null { $in } else { $text }
  $input | opencc -c t2s.json
}
# }}}
def copr [id: int] { # checkout a pull request {{{2
    git fetch origin $"pull/($id)/head:pr-($id)"
    git switch $"pr-($id)"
}
# }}}
# }}}

$env.path ++= ["~/bin"]

source $"($nu.default-config-dir)/zoxide.nu"

source $"($nu.default-config-dir)/completions/git.nu"
# source $"($nu.default-config-dir)/completions/rg.nu"
source $"($nu.default-config-dir)/completions/uv.nu"

source ~/local.nu

# vim:fdm=marker:fdl=0
