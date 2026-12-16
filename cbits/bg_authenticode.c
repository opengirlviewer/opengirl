/* [BETAGATE] Authenticode check for a downloaded beta installer (item 42, 2026-12-06).
 *
 * bg_authenticode_check(path, allowNetwork, signerCN, cap, issuerCN, cap, &status, &revocationUnknown, &timestamped)
 *
 *   0  signature valid, chains to a trusted root, signer and issuer common names copied out
 *   1  no signature (or not a signable file)
 *   2  signature present but the file was changed after signing (bad digest)
 *   3  chain not trusted (untrusted root, broken chain, explicitly distrusted)
 *   4  signing certificate expired and the signature carries no timestamp
 *   5  certificate revoked
 *   6  any other WinVerifyTrust failure (status carries the HRESULT)
 *   7  not supported on this OS (non-Windows build: the caller must refuse)
 *   8  verified, but the signer's names could not be read (the caller must refuse)
 *
 * Revocation: the whole chain except the root is checked. With allowNetwork == 0 only cached CRL/OCSP
 * answers are used (the at-start re-check must not wait on the network). A revocation server that cannot
 * be reached is NOT a revocation: we re-run with revocation off and set *revocationUnknown = 1 so the log
 * says so. A certificate that IS revoked always refuses.
 *
 * The CALLER pins who signed it (signer CN exact, issuer CN prefix); this file only reports the names.
 * Never pops UI (WTD_UI_NONE, hwnd = INVALID_HANDLE_VALUE). Always closes the WinVerifyTrust state.
 *
 * [ITEM42 F3, 2026-12-07] Verify and launch the SAME bytes. The launch path holds the file open from before the
 * hash until the launch call returns, and every check reads through that one handle:
 *   bg_hold_open(path, &h, &err)    0 = held: GENERIC_READ, share READ only (no WRITE, no DELETE), so while the
 *                                   handle is open nobody can write, rename or delete the file. A file someone
 *                                   already has open for writing / deleting cannot be held: 1 + err 32
 *                                   (ERROR_SHARING_VIOLATION). 1 = other failure (+err). 7 = not Windows.
 *   bg_hold_close(h)
 *   bg_sha256_handle(h, out32, &size, &err)          0 = hashed from byte 0 through the handle; 1 = read failed
 *   bg_authenticode_check_handle(path, h, ...)       bg_authenticode_check, with WinVerifyTrust reading through h
 * Starting the held file still works: an image load opens for execute + read with read sharing, which the hold
 * allows; the hold only refuses writers, renamers and deleters.
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include "bg_sha256.h"

#ifdef _WIN32
#include <windows.h>
#include <wincrypt.h>
#include <wintrust.h>
#include <softpub.h>

/* h = NULL: WinVerifyTrust opens the path itself. h set: it reads through the held handle, from byte 0. */
static LONG verify_once(const wchar_t *path, HANDLE h, DWORD revocation, DWORD provFlags, WINTRUST_DATA *wd,
                        WINTRUST_FILE_INFO *fi, GUID *action)
{
    ZeroMemory(fi, sizeof *fi);
    fi->cbStruct = sizeof *fi;
    fi->pcwszFilePath = path;
    if (h) {
        LARGE_INTEGER zero;
        zero.QuadPart = 0;
        (void)SetFilePointerEx(h, zero, NULL, FILE_BEGIN);
        fi->hFile = h;
    }
    ZeroMemory(wd, sizeof *wd);
    wd->cbStruct = sizeof *wd;
    wd->dwUIChoice = WTD_UI_NONE;
    wd->fdwRevocationChecks = revocation;
    wd->dwUnionChoice = WTD_CHOICE_FILE;
    wd->pFile = fi;
    wd->dwStateAction = WTD_STATEACTION_VERIFY;
    wd->dwProvFlags = provFlags;
    return WinVerifyTrust((HWND)INVALID_HANDLE_VALUE, action, wd);
}

static void close_state(WINTRUST_DATA *wd, GUID *action)
{
    wd->dwStateAction = WTD_STATEACTION_CLOSE;
    (void)WinVerifyTrust((HWND)INVALID_HANDLE_VALUE, action, wd);
}

static int is_revocation_unreachable(LONG st)
{
    return st == (LONG)CERT_E_REVOCATION_FAILURE || st == (LONG)CRYPT_E_REVOCATION_OFFLINE
        || st == (LONG)CRYPT_E_NO_REVOCATION_CHECK;
}

static int check_impl(const wchar_t *path, HANDLE h, int allowNetwork,
                      wchar_t *signerCN, int signerCap, wchar_t *issuerCN, int issuerCap,
                      uint32_t *statusOut, int *revocationUnknown, int *timestamped)
{
    GUID action = WINTRUST_ACTION_GENERIC_VERIFY_V2;
    WINTRUST_FILE_INFO fi;
    WINTRUST_DATA wd;
    DWORD flags = WTD_REVOCATION_CHECK_CHAIN_EXCLUDE_ROOT | (allowNetwork ? 0 : WTD_CACHE_ONLY_URL_RETRIEVAL);
    LONG st;
    int rc;

    if (signerCap > 0) signerCN[0] = 0;
    if (issuerCap > 0) issuerCN[0] = 0;
    *revocationUnknown = 0;
    *timestamped = 0;

    st = verify_once(path, h, WTD_REVOKE_WHOLECHAIN, flags, &wd, &fi, &action);
    if (is_revocation_unreachable(st)) {
        close_state(&wd, &action);
        *revocationUnknown = 1;
        st = verify_once(path, h, WTD_REVOKE_NONE, flags, &wd, &fi, &action);
    }
    *statusOut = (uint32_t)st;

    switch ((unsigned long)st) {
    case ERROR_SUCCESS: rc = 0; break;
    case (unsigned long)TRUST_E_NOSIGNATURE:
    case (unsigned long)TRUST_E_SUBJECT_FORM_UNKNOWN:
    case (unsigned long)TRUST_E_PROVIDER_UNKNOWN: rc = 1; break;
    case (unsigned long)TRUST_E_BAD_DIGEST: rc = 2; break;
    case (unsigned long)CERT_E_UNTRUSTEDROOT:
    case (unsigned long)CERT_E_CHAINING:
    case (unsigned long)TRUST_E_EXPLICIT_DISTRUST:
    case (unsigned long)TRUST_E_SUBJECT_NOT_TRUSTED:
    case (unsigned long)CERT_E_UNTRUSTEDTESTROOT: rc = 3; break;
    case (unsigned long)CERT_E_EXPIRED: rc = 4; break;
    case (unsigned long)CRYPT_E_REVOKED:
    case (unsigned long)CERT_E_REVOKED: rc = 5; break;
    default: rc = 6; break;
    }

    if (rc == 0) {
        CRYPT_PROVIDER_DATA *pd = WTHelperProvDataFromStateData(wd.hWVTStateData);
        CRYPT_PROVIDER_SGNR *sg = pd ? WTHelperGetProvSignerFromChain(pd, 0, FALSE, 0) : NULL;
        CRYPT_PROVIDER_CERT *pc = sg ? WTHelperGetProvCertFromChain(sg, 0) : NULL;
        if (!pc || !pc->pCert) {
            rc = 8;
        } else {
            DWORD a = CertGetNameStringW(pc->pCert, CERT_NAME_ATTR_TYPE, 0, (void *)szOID_COMMON_NAME,
                                         signerCN, (DWORD)signerCap);
            DWORD b = CertGetNameStringW(pc->pCert, CERT_NAME_ATTR_TYPE, CERT_NAME_ISSUER_FLAG,
                                         (void *)szOID_COMMON_NAME, issuerCN, (DWORD)issuerCap);
            if (a <= 1 || b <= 1) rc = 8;   /* 1 = just the NUL: no common name */
            *timestamped = (sg->csCounterSigners > 0) ? 1 : 0;
        }
    }
    close_state(&wd, &action);
    return rc;
}

int bg_authenticode_check(const wchar_t *path, int allowNetwork,
                          wchar_t *signerCN, int signerCap, wchar_t *issuerCN, int issuerCap,
                          uint32_t *statusOut, int *revocationUnknown, int *timestamped)
{
    return check_impl(path, NULL, allowNetwork, signerCN, signerCap, issuerCN, issuerCap,
                      statusOut, revocationUnknown, timestamped);
}

/* [ITEM42 F3] path = the held file's own path (WinVerifyTrust wants both); h from bg_hold_open. */
int bg_authenticode_check_handle(const wchar_t *path, void *h, int allowNetwork,
                                 wchar_t *signerCN, int signerCap, wchar_t *issuerCN, int issuerCap,
                                 uint32_t *statusOut, int *revocationUnknown, int *timestamped)
{
    if (!h || (HANDLE)h == INVALID_HANDLE_VALUE) {   /* never fall back to the path: refuse */
        if (signerCap > 0) signerCN[0] = 0;
        if (issuerCap > 0) issuerCN[0] = 0;
        *statusOut = (uint32_t)ERROR_INVALID_HANDLE;
        *revocationUnknown = 0;
        *timestamped = 0;
        return 6;
    }
    return check_impl(path, (HANDLE)h, allowNetwork, signerCN, signerCap, issuerCN, issuerCap,
                      statusOut, revocationUnknown, timestamped);
}

int bg_hold_open(const wchar_t *path, void **hOut, uint32_t *err)
{
    HANDLE h;
    *hOut = NULL;
    *err = 0;
    h = CreateFileW(path, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING,
                    FILE_ATTRIBUTE_NORMAL | FILE_FLAG_SEQUENTIAL_SCAN, NULL);
    if (h == INVALID_HANDLE_VALUE) {
        *err = (uint32_t)GetLastError();
        return 1;
    }
    *hOut = (void *)h;
    return 0;
}

void bg_hold_close(void *h)
{
    if (h && (HANDLE)h != INVALID_HANDLE_VALUE) CloseHandle((HANDLE)h);
}

int bg_sha256_handle(void *h, uint8_t out[32], uint64_t *size, uint32_t *err)
{
    enum { CHUNK = 1 << 20 };
    LARGE_INTEGER zero;
    bg_sha256_ctx c;
    uint8_t *buf;
    DWORD got;

    memset(out, 0, 32);
    *size = 0;
    *err = 0;
    zero.QuadPart = 0;
    if (!SetFilePointerEx((HANDLE)h, zero, NULL, FILE_BEGIN)) {
        *err = (uint32_t)GetLastError();
        return 1;
    }
    buf = (uint8_t *)malloc(CHUNK);
    if (!buf) {
        *err = (uint32_t)ERROR_NOT_ENOUGH_MEMORY;
        return 1;
    }
    bg_sha256_init(&c);
    for (;;) {
        if (!ReadFile((HANDLE)h, buf, CHUNK, &got, NULL)) {
            *err = (uint32_t)GetLastError();
            free(buf);
            return 1;
        }
        if (got == 0) break;
        bg_sha256_update(&c, buf, got);
        *size += got;
    }
    free(buf);
    bg_sha256_final(&c, out);
    return 0;
}

#else  /* not Windows: there is nothing to verify against, so the caller must refuse */

int bg_authenticode_check(const wchar_t *path, int allowNetwork,
                          wchar_t *signerCN, int signerCap, wchar_t *issuerCN, int issuerCap,
                          uint32_t *statusOut, int *revocationUnknown, int *timestamped)
{
    (void)path; (void)allowNetwork;
    if (signerCap > 0) signerCN[0] = 0;
    if (issuerCap > 0) issuerCN[0] = 0;
    *statusOut = 0;
    *revocationUnknown = 0;
    *timestamped = 0;
    return 7;
}

int bg_authenticode_check_handle(const wchar_t *path, void *h, int allowNetwork,
                                 wchar_t *signerCN, int signerCap, wchar_t *issuerCN, int issuerCap,
                                 uint32_t *statusOut, int *revocationUnknown, int *timestamped)
{
    (void)h;
    return bg_authenticode_check(path, allowNetwork, signerCN, signerCap, issuerCN, issuerCap,
                                 statusOut, revocationUnknown, timestamped);
}

int bg_hold_open(const wchar_t *path, void **hOut, uint32_t *err)
{
    (void)path;
    *hOut = NULL;
    *err = 0;
    return 7;
}

void bg_hold_close(void *h) { (void)h; }

int bg_sha256_handle(void *h, uint8_t out[32], uint64_t *size, uint32_t *err)
{
    (void)h;
    memset(out, 0, 32);
    *size = 0;
    *err = 0;
    return 7;
}

#endif
