// The ways a request can end without a result.

/** An answer that is not 200. Without a code it goes out as plain text, as the web server below SAP Gateway does it. */
export class GatewayError extends Error {
  constructor(status, code, text, headers) {
    super(text);
    Object.assign(this, { status, code, headers });
  }
}
/** The line is cut. A service may throw it after its work: SAP has written, but nobody hears of it. */
export class NoAnswer extends Error {}
