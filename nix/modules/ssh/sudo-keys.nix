# keys trusted for pam_ssh_agent_auth sudo, never for login. Each is held
# only by the sudo agent on its hub (see sudoAgent in client.nix).
[
  "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJqkUnhTJdiPckPuOSRSehi4GHCc1E0niIH28Klx0nQx janus-deploy@hyperion"
  "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIONnZLO3QG4DCU61LSiTrfTlXQtasRneSIc5yoeTtalw janus-deploy@eos"
]
