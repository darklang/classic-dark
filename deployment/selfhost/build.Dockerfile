# Builds the editor's files and the servers from this checkout, in the image CI builds in
# (darklang/dark-classic-base:ci-<tag> on Docker Hub; `./selfhost build` picks the tag that
# matches this checkout). `./selfhost build` writes the results back into the checkout
# (backend/static and backend/Build/out/*/Release/net10.0/linux-x64/publish), and
# containers/build packs them into the server images. The same steps as CI's build jobs.
ARG CI_IMAGE
FROM ${CI_IMAGE} AS build
ENV IN_DEV_CONTAINER=true
WORKDIR /home/dark/app
COPY --chown=dark:dark . .
# The editor: ReScript, CSS, then client/static (fonts, icons) into backend/static
RUN --mount=type=cache,target=/home/dark/.npm,uid=1000,gid=1000 mkdir -p backend/static \
    && scripts/build/compile-project client
# The servers, then the editor's Blazor (WebAssembly) part
RUN --mount=type=cache,target=/home/dark/.nuget,uid=1000,gid=1000 \
    cd backend \
    && dotnet tool restore \
    && dotnet paket restore \
    && for p in ApiServer BwdServer QueueWorker CronChecker ExecHost; do \
         dotnet publish -c Release "src/$p/$p.fsproj" /p:DebugType=None /p:DebugSymbols=false || exit 1; \
       done \
    && dotnet publish -c Release src/Wasm/Wasm.fsproj \
    && cp -f src/Wasm/static/BlazorWorker.js static/ \
    && rm -rf static/blazor \
    && cp -r Build/out/Wasm/Release/net10.0/publish/wwwroot/_framework static/blazor
RUN cp client/static/favicon-32x32.png backend/static/ && scripts/build/_generate-etags

FROM scratch
COPY --from=build /home/dark/app/backend/static /backend/static
COPY --from=build /home/dark/app/backend/Build/out/ApiServer/Release/net10.0/linux-x64/publish /backend/Build/out/ApiServer/Release/net10.0/linux-x64/publish
COPY --from=build /home/dark/app/backend/Build/out/BwdServer/Release/net10.0/linux-x64/publish /backend/Build/out/BwdServer/Release/net10.0/linux-x64/publish
COPY --from=build /home/dark/app/backend/Build/out/QueueWorker/Release/net10.0/linux-x64/publish /backend/Build/out/QueueWorker/Release/net10.0/linux-x64/publish
COPY --from=build /home/dark/app/backend/Build/out/CronChecker/Release/net10.0/linux-x64/publish /backend/Build/out/CronChecker/Release/net10.0/linux-x64/publish
COPY --from=build /home/dark/app/backend/Build/out/ExecHost/Release/net10.0/linux-x64/publish /backend/Build/out/ExecHost/Release/net10.0/linux-x64/publish
