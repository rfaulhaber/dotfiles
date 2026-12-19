# Where each fleet host's sshd listens. janus has no LAN address because it
# accepts SSH only over netbird.
{
  netbirdName = name: "${name}.netbird.selfhosted";

  # The default order puts ed25519 ahead of ML-DSA, so this keeps ML-DSA first
  # if a host ever has both pinned. The leading ^ keeps the rest of the
  # default list after it.
  hostKeyAlgorithms = "^ssh-mldsa44-ed25519";

  hosts = {
    atlas = {
      address = "192.168.0.3";
      port = 10222;
    };
    hecate = {
      address = "192.168.0.77";
      port = 17263;
    };
    janus = {
      address = null;
      port = 6674;
    };
    pallas = {
      address = "192.168.0.2";
      port = 12981;
    };
    prometheus = {
      address = "192.168.0.228";
      port = 13571;
    };
    vulcan = {
      address = "192.168.0.105";
      port = 13308;
    };
  };
}
