# on hyperion gcr-ssh-agent is the ssh-agent. nix doesn't set this correctly
# for nushell, so we need to make sure it's set properly
$env.SSH_AUTH_SOCK = $"($env.XDG_RUNTIME_DIR)/gcr/ssh"
