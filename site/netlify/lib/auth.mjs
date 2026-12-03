// Verifies the Firebase ID token sent by the site as "Authorization: Bearer <token>".
//
// Checks the signature against Google's published keys and the claims Firebase
// documents for ID tokens (issuer, audience = project id, RS256 only, subject,
// auth time). Accepts only Google and email-and-password sign-ins with a
// verified email, matching the Shiny app's rules.

import { createRemoteJWKSet, jwtVerify } from 'jose';

const JWKS_URL = 'https://www.googleapis.com/service_accounts/v1/jwk/securetoken@system.gserviceaccount.com';
const PROVIDERS = ['google.com', 'password'];
const TOKEN_RE = /^Bearer ([A-Za-z0-9_-]+\.[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+)$/;
// The ways a token itself can be wrong. Any other failure (Google's key list
// timing out or coming back broken, no network) is the check failing, not the
// sign-in, and is reported as "try again" (503), not "sign in again".
const TOKEN_ERRORS = new Set([
  'ERR_JWT_EXPIRED', 'ERR_JWT_CLAIM_VALIDATION_FAILED', 'ERR_JWT_INVALID', 'ERR_JWS_INVALID',
  'ERR_JWS_SIGNATURE_VERIFICATION_FAILED', 'ERR_JOSE_ALG_NOT_ALLOWED', 'ERR_JOSE_NOT_SUPPORTED',
  'ERR_JWKS_NO_MATCHING_KEY', 'ERR_JWKS_MULTIPLE_MATCHING_KEYS',
]);

let remoteKeys = null;

export class AuthError extends Error {
  constructor(status, code, message) {
    super(message);
    this.status = status;
    this.code = code;
  }
}

/**
 * @param {Request} req
 * @param {{projectId: string, keys?: Function, now?: number}} opts  keys and now are for tests
 * @returns {Promise<{uid: string, email: string, provider: string, authTime: number}>}  authTime: when the person last signed in (seconds)
 */
export async function verifyFirebaseToken(req, { projectId, keys, now } = {}) {
  if (!projectId) throw new AuthError(500, 'not_configured', 'Sign-in is not configured.');
  const m = TOKEN_RE.exec(req.headers.get('authorization') || '');
  if (!m) throw new AuthError(401, 'signin_required', 'Please sign in.');

  const keySet = keys || (remoteKeys ||= createRemoteJWKSet(new URL(JWKS_URL)));
  let payload;
  try {
    ({ payload } = await jwtVerify(m[1], keySet, {
      issuer: `https://securetoken.google.com/${projectId}`,
      audience: projectId,
      algorithms: ['RS256'],
      clockTolerance: 5,
      ...(now ? { currentDate: new Date(now * 1000) } : {}),
    }));
  } catch (e) {
    if (TOKEN_ERRORS.has(e?.code)) {
      throw new AuthError(401, 'invalid_token', 'Your sign-in has expired. Please sign in again.');
    }
    console.error('token check unavailable:', e?.code || e?.name || 'error');
    throw new AuthError(503, 'auth_unavailable', 'Sign-in could not be checked. Please try again in a moment.');
  }

  const t = now ?? Math.floor(Date.now() / 1000);
  if (typeof payload.sub !== 'string' || payload.sub.length < 1 || payload.sub.length > 128) {
    throw new AuthError(401, 'invalid_token', 'Your sign-in was not recognized.');
  }
  if (typeof payload.iat !== 'number' || payload.iat > t + 5 ||
      typeof payload.auth_time !== 'number' || payload.auth_time > t + 5) {
    throw new AuthError(401, 'invalid_token', 'Your sign-in was not recognized.');
  }
  const provider = payload.firebase?.sign_in_provider;
  if (!PROVIDERS.includes(provider)) {
    throw new AuthError(403, 'provider', 'Please sign in with Google or with your email and password.');
  }
  if (payload.email_verified !== true || typeof payload.email !== 'string' || !payload.email) {
    throw new AuthError(403, 'unverified', 'Please verify your email address first.');
  }
  return { uid: payload.sub, email: payload.email, provider, authTime: payload.auth_time };
}

// Firebase only deletes a sign-in made in the last five minutes. The server
// holds account deletion to the same rule, so a token from an old session
// cannot delete the data, and the data and the sign-in go together.
export const RECENT_SIGNIN_SECONDS = 300;
export function signedInRecently(who, now = Math.floor(Date.now() / 1000), maxSeconds = RECENT_SIGNIN_SECONDS) {
  return typeof who?.authTime === 'number' && now - who.authTime <= maxSeconds;
}
