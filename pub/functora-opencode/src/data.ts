export function asRecord(
  value: unknown,
): Record<string, unknown> | undefined {
  return typeof value === "object" && value !== null && !Array.isArray(value)
    ? (value as Record<string, unknown>)
    : undefined;
}

export function sessionIDOfData(data: unknown): string {
  const record = asRecord(data);
  if (!record) return "";
  if (typeof record.sessionID === "string") return record.sessionID;
  const form = asRecord(record.form);
  return form && typeof form.sessionID === "string" ? form.sessionID : "";
}
