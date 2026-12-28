#!/usr/bin/env nu

# Approves a Moonlight device waiting to pair with the local Wolf server, over
# Wolf's management socket. Only root can open that socket, so run it with sudo;
# from another machine, `ssh -t <host> sudo wolf-pair`. The socket comes from
# $env.WOLF_SOCKET.

def fail [message: string] {
    print -e $"wolf-pair: ($message)"
    exit 1
}

def api [path: string, body?: record]: nothing -> record {
    let socket = $env.WOLF_SOCKET? | default "/tmp/sockets/wolf.sock"
    let request = if $body == null { [] } else {
        ["--header" "Content-Type: application/json" "--data" ($body | to json --raw)]
    }
    let result = ^curl --silent --show-error --max-time 10 --unix-socket $socket ...$request $"http://localhost/api/v1/($path)" | complete
    if $result.exit_code != 0 {
        fail $"cannot reach Wolf at ($socket), is it running and are you root? ($result.stderr | str trim)"
    }
    let response = $result.stdout | from json
    if not $response.success {
        fail ($response.error? | default "Wolf refused the request")
    }
    $response
}

def pending []: nothing -> table {
    api "pair/pending" | get requests
}

def paired-ids []: nothing -> list<string> {
    api "clients" | get clients | each { get client_id }
}

# Wolf acknowledges any PIN and checks it with the device afterwards, so only a
# new entry among the paired clients shows that it was right.
def wait-for-new-client [before: list<string>]: nothing -> bool {
    for _ in 1..10 {
        if (paired-ids | any {|id| $id not-in $before }) { return true }
        sleep 1sec
    }
    false
}

# Approve a waiting device; prompts for the PIN Moonlight shows when none is given.
def main [
    pin?: string # the four-digit PIN shown by Moonlight
] {
    let requests = pending
    if ($requests | is-empty) {
        fail "no device is waiting; start pairing in Moonlight first"
    }

    let request = if ($requests | length) == 1 { $requests | first } else {
        $requests | input list --display client_ip "Which device?"
    }
    if $request == null { fail "canceled" }

    print $"Pairing request from ($request.client_ip)"
    let pin = $pin | default { input "PIN shown by Moonlight: " } | str trim
    if $pin !~ '^\d{4}$' { fail "the PIN is four digits" }

    let before = paired-ids
    api "pair/client" {pair_secret: $request.pair_secret, pin: $pin} | ignore

    if (wait-for-new-client $before) {
        print $"Paired ($request.client_ip)"
    } else {
        fail "PIN sent, but no new device appeared. If Moonlight reports a wrong PIN, start pairing again; a device that was already paired is not counted as new."
    }
}

# List the devices waiting to pair.
def "main pending" []: nothing -> table {
    pending | select client_ip
}
