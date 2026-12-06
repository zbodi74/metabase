// POC: the Tailscale card under Admin > Databases (design ~/cases/designs/tailscale-db-connectivity, sections 4
// and 5.2). The key is the `tailscale-auth-key` setting; connect and disconnect drive `tailscale-desired-state`.
import { useState } from "react";
import { t } from "ttag";

import {
  useConnectTailscaleMutation,
  useDisconnectTailscaleMutation,
  useGetTailscaleStatusQuery,
} from "metabase/api";
import { getErrorMessage } from "metabase/api/utils/errors";
import { useUpdateSettingMutation } from "metabase/settings";
import {
  Badge,
  Button,
  Card,
  Group,
  Loader,
  PasswordInput,
  Stack,
  Text,
  Title,
} from "metabase/ui";
import type {
  TailscalePreconditions,
  TailscaleStatus,
} from "metabase-types/api";

const PRECONDITION_CHECKS: Array<keyof TailscalePreconditions> = [
  "running",
  "tagged",
  "route_all",
  "shields_up",
  "no_exit_node",
];

const getPreconditionLabel = (check: keyof TailscalePreconditions) =>
  ({
    running: t`Running`,
    tagged: t`Tagged node`,
    route_all: t`Accepts subnet routes`,
    shields_up: t`Shields up (no inbound connections)`,
    no_exit_node: t`No exit node`,
  })[check];

type ConnectionSummary = {
  label: string;
  color: "positive" | "neutral" | "warning" | "negative";
};

export function getConnectionSummary(
  status: TailscaleStatus,
): ConnectionSummary {
  const state = status.proxy?.state;
  if (status.desired_state === "disconnected") {
    return { label: t`Disconnected`, color: "neutral" };
  }
  if (state === "Running") {
    const preconditions = status.proxy?.preconditions;
    const safe =
      preconditions == null || Object.values(preconditions).every(Boolean);
    return safe
      ? { label: t`Connected`, color: "positive" }
      : { label: t`Unsafe configuration`, color: "negative" };
  }
  if (state === "Unavailable") {
    return { label: t`Proxy unavailable`, color: "negative" };
  }
  return { label: t`Not connected yet`, color: "warning" };
}

export function TailscaleCard() {
  const { data: status, isLoading, error } = useGetTailscaleStatusQuery();
  const [connect, connectResult] = useConnectTailscaleMutation();
  const [disconnect, disconnectResult] = useDisconnectTailscaleMutation();
  const [updateSetting, updateResult] = useUpdateSettingMutation();
  const [key, setKey] = useState("");

  if (isLoading) {
    return (
      <Card withBorder p="lg" mb="xl">
        <Loader size="sm" />
      </Card>
    );
  }
  if (error || !status) {
    return (
      <Card withBorder p="lg" mb="xl">
        <Text c="feedback-negative">
          {getErrorMessage(error, t`Couldn't load the Tailscale status.`)}
        </Text>
      </Card>
    );
  }

  const summary = getConnectionSummary(status);
  const proxy = status.proxy;
  const isConnected = status.desired_state === "connected";
  const actionError =
    connectResult.error ?? disconnectResult.error ?? updateResult.error;

  const saveKey = async () => {
    const result = await updateSetting({
      key: "tailscale-auth-key",
      value: key,
    });
    if (!result.error) {
      setKey("");
      await connect();
    }
  };

  return (
    <Card withBorder p="lg" mb="xl" data-testid="tailscale-card">
      <Stack gap="md">
        <Group justify="space-between" align="center">
          <Group gap="sm" align="center">
            <Title order={3}>{t`Tailscale`}</Title>
            <Badge variant="light" color={summary.color}>
              {summary.label}
            </Badge>
          </Group>
          {status.auth_key_set &&
            (isConnected ? (
              <Button
                variant="default"
                loading={disconnectResult.isLoading}
                onClick={() => disconnect()}
              >{t`Disconnect`}</Button>
            ) : (
              <Button
                variant="filled"
                loading={connectResult.isLoading}
                onClick={() => connect()}
              >{t`Connect`}</Button>
            ))}
        </Group>

        <Text c="text-secondary">
          {t`Databases with "Connect through Tailscale" turned on are reached over your tailnet. Metabase joins it as a tagged node that accepts no inbound connections.`}
        </Text>

        {proxy?.state === "Running" && (
          <Stack gap={4}>
            <DetailRow
              label={t`Node`}
              value={proxy.dns_name ?? proxy.hostname}
            />
            <DetailRow label={t`Tailnet`} value={proxy.tailnet} />
            <DetailRow
              label={t`Addresses`}
              value={proxy.tailscale_ips?.join(", ")}
            />
            <DetailRow label={t`Tags`} value={proxy.tags?.join(", ")} />
            <DetailRow label={t`Network policy`} value={proxy.host_dial} />
          </Stack>
        )}

        {proxy?.preconditions &&
          !Object.values(proxy.preconditions).every(Boolean) && (
            <Stack gap={2}>
              <Text
                fw="bold"
                c="feedback-negative"
              >{t`Safety checks failed:`}</Text>
              {PRECONDITION_CHECKS.filter(
                (check) => !proxy.preconditions?.[check],
              ).map((check) => (
                <Text key={check} c="feedback-negative">
                  {getPreconditionLabel(check)}
                </Text>
              ))}
            </Stack>
          )}

        {proxy?.last_error && (
          <Text c="feedback-negative" size="sm">
            {proxy.last_error}
          </Text>
        )}

        {status.auth_key_from_env ? (
          <Text size="sm" c="text-secondary">
            {t`The key is set by the MB_TAILSCALE_AUTH_KEY environment variable.`}
          </Text>
        ) : (
          <Group align="flex-end" gap="sm" wrap="nowrap">
            <PasswordInput
              style={{ flex: 1 }}
              label={t`OAuth client secret or auth key`}
              description={
                status.auth_key_set
                  ? t`A key is saved. Enter a new one to replace it.`
                  : t`Create an OAuth client in your Tailscale admin console with the devices scope and the tag:metabase tag.`
              }
              placeholder={status.auth_key_set ? "••••••••" : "tskey-client-…"}
              value={key}
              onChange={(event) => setKey(event.currentTarget.value)}
              autoComplete="off"
            />
            <Button
              variant="filled"
              disabled={key.trim() === ""}
              loading={updateResult.isLoading || connectResult.isLoading}
              onClick={saveKey}
            >{t`Save and connect`}</Button>
          </Group>
        )}

        {actionError != null && (
          <Text c="feedback-negative" size="sm">
            {getErrorMessage(actionError, t`Something went wrong.`)}
          </Text>
        )}
      </Stack>
    </Card>
  );
}

function DetailRow({ label, value }: { label: string; value?: string }) {
  if (!value) {
    return null;
  }
  return (
    <Group gap="sm" wrap="nowrap">
      <Text c="text-secondary" w="8rem">
        {label}
      </Text>
      <Text>{value}</Text>
    </Group>
  );
}

export function TailscaleNotEnabledCard() {
  return (
    <Card withBorder p="lg" mb="xl" data-testid="tailscale-card">
      <Stack gap="xs">
        <Title order={3}>{t`Tailscale`}</Title>
        <Text c="text-secondary">
          {t`Tailscale isn't enabled for this instance. Contact support to turn it on.`}
        </Text>
      </Stack>
    </Card>
  );
}
