export interface InternalLocation {
  readonly directory: string;
  readonly workspaceID?: string;
}

export interface PublicLocation {
  readonly directory: string;
}

function samePublicLocation(
  left: PublicLocation,
  right: PublicLocation,
): boolean {
  return left.directory === right.directory;
}

export function eventBelongsToLocation(
  pluginLocation: InternalLocation,
  eventLocation: PublicLocation | undefined,
  sessionLocation: PublicLocation | undefined,
): boolean {
  if (
    sessionLocation !== undefined &&
    !samePublicLocation(sessionLocation, pluginLocation)
  ) {
    return false;
  }
  return (
    eventLocation === undefined ||
    samePublicLocation(eventLocation, pluginLocation)
  );
}
