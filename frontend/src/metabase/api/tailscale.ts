import type { TailscaleStatus } from "metabase-types/api";

import { Api } from "./api";
import { invalidateTags, tag } from "./tags";

// POC: the Tailscale card under Admin > Databases (design ~/cases/designs/tailscale-db-connectivity, section 4).
export const tailscaleApi = Api.injectEndpoints({
  endpoints: (builder) => ({
    getTailscaleStatus: builder.query<TailscaleStatus, void>({
      query: () => ({
        method: "GET",
        url: "/api/database/tailscale/status",
      }),
      providesTags: () => [tag("tailscale")],
    }),
    connectTailscale: builder.mutation<TailscaleStatus, void>({
      query: () => ({
        method: "POST",
        url: "/api/database/tailscale/connect",
      }),
      invalidatesTags: (_, error) => invalidateTags(error, [tag("tailscale")]),
    }),
    disconnectTailscale: builder.mutation<TailscaleStatus, void>({
      query: () => ({
        method: "POST",
        url: "/api/database/tailscale/disconnect",
      }),
      invalidatesTags: (_, error) => invalidateTags(error, [tag("tailscale")]),
    }),
  }),
});

export const {
  useGetTailscaleStatusQuery,
  useConnectTailscaleMutation,
  useDisconnectTailscaleMutation,
} = tailscaleApi;
