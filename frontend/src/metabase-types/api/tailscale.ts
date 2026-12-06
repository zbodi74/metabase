// POC: GET /api/database/tailscale/status (design ~/cases/designs/tailscale-db-connectivity, section 4).

export type TailscaleMode = "disabled" | "managed" | "attached";

export type TailscalePreconditions = {
  running: boolean;
  tagged: boolean;
  route_all: boolean;
  shields_up: boolean;
  no_exit_node: boolean;
};

export type TailscaleProxyStatus = {
  /** tsnet's state (Running, NeedsLogin, ...), or NotStarted / Unavailable */
  state: string;
  version?: string;
  host_dial?: string;
  tailnet?: string;
  hostname?: string;
  dns_name?: string;
  tailscale_ips?: string[];
  tags?: string[];
  preconditions?: TailscalePreconditions;
  last_error?: string | null;
};

export type TailscaleStatus = {
  mode: TailscaleMode;
  desired_state: "connected" | "disconnected";
  auth_key_set: boolean;
  auth_key_from_env: boolean;
  hostname: string | null;
  proxy?: TailscaleProxyStatus;
};
