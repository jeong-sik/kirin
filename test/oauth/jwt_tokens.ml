(** Tokens and keys for {!Test_jwt} that other programs have made. *)

(** {1 From RFC 7515}

    Appendix A.1 to A.3. All of them have the same claims:
    [{"iss":"joe", "exp":1300819380, "http://example.com/is_root":true}]. *)

(** In base64url. *)
let rfc_secret =
  "AyM1SysPpbyDfgZld3umj1qzKObwVMkoqQ-EstJQLr_T-1qS0gZH75aKtMN3Yj0iPS4hcgUuTwjAzZr1Z9CA\
   ow"

let rfc_hs256 =
  "eyJ0eXAiOiJKV1QiLA0KICJhbGciOiJIUzI1NiJ9.eyJpc3MiOiJqb2UiLA0KICJleHAiOjEzMDA4MTkzODA\
   sDQogImh0dHA6Ly9leGFtcGxlLmNvbS9pc19yb290Ijp0cnVlfQ.dBjftJeZ4CVP-mB92K27uhbUJU1p1r_w\
   W1gFWFOEjXk"

let rfc_rs256 =
  "eyJhbGciOiJSUzI1NiJ9.eyJpc3MiOiJqb2UiLA0KICJleHAiOjEzMDA4MTkzODAsDQogImh0dHA6Ly9leGF\
   tcGxlLmNvbS9pc19yb290Ijp0cnVlfQ.cC4hiUPoj9Eetdgtv3hF80EGrhuB__dzERat0XF9g2VtQgr9PJbu\
   3XOiZj5RZmh7AAuHIm4Bh-0Qc_lF5YKt_O8W2Fp5jujGbds9uJdbF9CUAr7t1dnZcAcQjbKBYNX4BAynRFdi\
   uB--f_nZLgrnbyTyWzO75vRK5h6xBArLIARNPvkSjtQBMHlb1L07Qe7K0GarZRmB_eSN9383LcOLn6_dO--x\
   i12jzDwusC-eOkHWEsqtFZESc6BfI7noOPqvhJ1phCnvWh6IeYI2w9QOYEUipUTI8np6LbgGY9Fs98rqVt5A\
   XLIhWkWywlVmtVrBp0igcN_IoypGlUPQGe77Rw"

let rfc_es256 =
  "eyJhbGciOiJFUzI1NiJ9.eyJpc3MiOiJqb2UiLA0KICJleHAiOjEzMDA4MTkzODAsDQogImh0dHA6Ly9leGF\
   tcGxlLmNvbS9pc19yb290Ijp0cnVlfQ.DtEhU3ljbEg8L38VWAfUAqOyKAM6-Xx-F4GawxaepmXFCgfTjDxw\
   5djxLa8ISlSApmWQxfKTUJqPP3-Kg6NU1Q"

(** The public halves of the keys, without a [kid] as they are in the RFC. *)
let rfc_keys =
  {|{"keys":[{"kty":"RSA","n":"ofgWCuLjybRlzo0tZWJjNiuSfb4p4fAkd_wWJcyQoTbji9k0l8W26mPddxHmfHQp-Vaw-4qPCJrcS2mJPMEzP1Pt0Bm4d4QlL-yRT-SFd2lZS-pCgNMsD1W_YpRPEwOWvG6b32690r2jZ47soMZo9wGzjb_7OMg0LOL-bSf63kpaSHSXndS5z5rexMdbBYUsLA9e-KXBdQOS-UTo7WTBEMa2R2CapHg665xsmtdVMTBQY4uDZlxvb3qCo5ZwKh9kG4LT6_I5IhlJH7aGhyxXFvUK-DWNmoudF8NAco9_h9iaGNj8q2ethFkMLs91kzk2PAcDTW9gb54h4FRWyuXpoQ","e":"AQAB"},{"kty":"EC","crv":"P-256","x":"f83OJ3D2xF1Bg8vub9tLe1gHMzV76e8Tus9uPHvRVEU","y":"x_FEzRu9m36HLN_tue659LNpXW6pCyStikYjKIWI5a0"}]}|}

(** {1 From OpenSSL}

    Made with the [crypto] module of Node. The private keys are gone. The claims are
    [iss] ["https://login.example.com"], [aud] with ["https://api.example.com"] and
    ["https://other.example.com"], [sub] ["user-1"], [iat] 1800000000 and [exp]
    1800003600. *)

let issuer = "https://login.example.com"
let audience = "https://api.example.com"
let signed_at = 1_800_000_000.

(** Usable are [rsa-1] and [ec-1]. There are also an RSA key with 1024 bits, a key of
    the curve P-384, and one for encryption. *)
let keys =
  {|{"keys":[
{"kty":"RSA","n":"n_RpSiqLIPKjLuloS9wNvFk1tIm-iMnYVwOStWvb8DJBQMLT2pClKCPQcymfaKkJhSgNjHI2tzW4sfUXWo6txUwXemLBDTE8xsUil9z2wKQ9jpebLARz3F_vhN7WiVJTBDk1eNOaFrCRBboTtx8tJgdySJkPcaK6P6TjMPn7jVdoEtFFUG2sSA-8xJgefQ-Tp0WcaDr08wAQp6GOkPRkXLTg2GZ9CM2xvIyYCLiRv8bwgmxqYOUoJfsWJuiWe004mWDKIgc6ByMPCUt-bPKps02C9qYwHvUANKmE8jky8J0KH03W66daz_XoD5p8H5c3-uLnLVrnSISRttJ11sR1OQ","e":"AQAB","kid":"rsa-1","use":"sig","alg":"RS256"},
{"kty":"EC","x":"WAQW0hPSZzZAqEAjstgBvJZ-x2Yj8sm84rT6UlzzqqE","y":"FsjbchzKNcL1G4i5hnz16xp7XLE0P4QyNRULYIwp8yE","crv":"P-256","kid":"ec-1","use":"sig"},
{"kty":"RSA","n":"7sEc0BRqCHAPeIHeP22enDIbuM3oEf5W8JVuWN5Ivgzoo_oQ0DOH1HkbbTpBnwb1jzYxAwTd0yjvoZMoPfSXNjZ8uoYpOKMxbM2VGloeiHIjcCdHraA4L6W_g36Rz2yKwNqwSziHemUSq-t7vb5Cv0CIuEf8jvgQsnIhvnD348c","e":"AQAB","kid":"short","use":"sig","alg":"RS256"},
{"kty":"EC","x":"j9lPShVIsrBARQlWnxIgkhPTy51tsmGzOyFANeNI4AUhX8h9Z5pgTP-ssGMjm0c5","y":"6TW0bOtte27aFsPpOGu0P_Q0S--ndI2Sc_Vz-YVeU8mtZRiwUVjOngJDxSn0KP5d","crv":"P-384","kid":"p384","use":"sig","alg":"ES384"},
{"kty":"RSA","n":"n_RpSiqLIPKjLuloS9wNvFk1tIm-iMnYVwOStWvb8DJBQMLT2pClKCPQcymfaKkJhSgNjHI2tzW4sfUXWo6txUwXemLBDTE8xsUil9z2wKQ9jpebLARz3F_vhN7WiVJTBDk1eNOaFrCRBboTtx8tJgdySJkPcaK6P6TjMPn7jVdoEtFFUG2sSA-8xJgefQ-Tp0WcaDr08wAQp6GOkPRkXLTg2GZ9CM2xvIyYCLiRv8bwgmxqYOUoJfsWJuiWe004mWDKIgc6ByMPCUt-bPKps02C9qYwHvUANKmE8jky8J0KH03W66daz_XoD5p8H5c3-uLnLVrnSISRttJ11sR1OQ","e":"AQAB","kid":"for-encryption","use":"enc"}
]}|}

let rs256 =
  "eyJhbGciOiJSUzI1NiIsImtpZCI6InJzYS0xIiwidHlwIjoiSldUIn0.eyJpc3MiOiJodHRwczovL2xvZ2lu\
   LmV4YW1wbGUuY29tIiwiYXVkIjpbImh0dHBzOi8vYXBpLmV4YW1wbGUuY29tIiwiaHR0cHM6Ly9vdGhlci5l\
   eGFtcGxlLmNvbSJdLCJzdWIiOiJ1c2VyLTEiLCJpYXQiOjE4MDAwMDAwMDAsImV4cCI6MTgwMDAwMzYwMH0.\
   kLwmvnErpejxpwQ3EWDvd6G_K9yU1QPQZj4FoWxwKEmmhjTVOcTiJB6Rhmmd-VSfYn8K2pxnY2nO7P_l0UmT\
   lmo2ydpStN3scFO8Ktc4c7Y1Amq4l-qBeCwwuDCNqfjNrZ1IlWp39TK1kxNcNdsbgM9Kgo9FjFB6zHyGtE0m\
   YkHwjqkCrXwMw9jo8Db8GRcLYjGZwqHRD7hwfQ1EGDXiF_XFVTcwNYT3-Mv9Yd_2tFnvbW13veatBRfNP-mZ\
   JfoD6SfwLM9leU69VE9UsSBrzOmpZ2N-5DmRWkObmpro11LYbljFsBbNSPbWGql7Wx1pGMTz33LDEcAwqnFi\
   09_Nfw"

let es256 =
  "eyJhbGciOiJFUzI1NiIsImtpZCI6ImVjLTEiLCJ0eXAiOiJKV1QifQ.eyJpc3MiOiJodHRwczovL2xvZ2luL\
   mV4YW1wbGUuY29tIiwiYXVkIjpbImh0dHBzOi8vYXBpLmV4YW1wbGUuY29tIiwiaHR0cHM6Ly9vdGhlci5le\
   GFtcGxlLmNvbSJdLCJzdWIiOiJ1c2VyLTEiLCJpYXQiOjE4MDAwMDAwMDAsImV4cCI6MTgwMDAwMzYwMH0.U\
   pfBw8xxuC8wGyfa8unWy9pC1muLZfTYp_wXzUcgGVr07iYTFCiMXRMHHbggR1IIHNg4fWMuawhGtawUSWx7e\
   w"

(** The signature as a DER sequence, which is what OpenSSL makes unless told
    otherwise. *)
let es256_in_der =
  "eyJhbGciOiJFUzI1NiIsImtpZCI6ImVjLTEiLCJ0eXAiOiJKV1QifQ.eyJpc3MiOiJodHRwczovL2xvZ2luL\
   mV4YW1wbGUuY29tIiwiYXVkIjpbImh0dHBzOi8vYXBpLmV4YW1wbGUuY29tIiwiaHR0cHM6Ly9vdGhlci5le\
   GFtcGxlLmNvbSJdLCJzdWIiOiJ1c2VyLTEiLCJpYXQiOjE4MDAwMDAwMDAsImV4cCI6MTgwMDAwMzYwMH0.M\
   EUCIQDB3ZyQ163OzjERvwlrQOsFTMWk-ygtq2MERWNaDUZXDQIgS5uZfUn9aZAIZ_2L-Ho_QJgtemiNIdYpa\
   TXKqZcjRkY"

(** Signed with the RSA key of 1024 bits. *)
let short_key =
  "eyJhbGciOiJSUzI1NiIsImtpZCI6InNob3J0IiwidHlwIjoiSldUIn0.eyJpc3MiOiJodHRwczovL2xvZ2lu\
   LmV4YW1wbGUuY29tIiwiYXVkIjpbImh0dHBzOi8vYXBpLmV4YW1wbGUuY29tIiwiaHR0cHM6Ly9vdGhlci5l\
   eGFtcGxlLmNvbSJdLCJzdWIiOiJ1c2VyLTEiLCJpYXQiOjE4MDAwMDAwMDAsImV4cCI6MTgwMDAwMzYwMH0.\
   BXnVAGPZ7WPV_Mi9VN2e5iOLXj28EvcZolK1dEDrweCn4EFlx6EobjBAW6t7a5Svt2hvKpCTVqjDWhcUHFCQ\
   OLiZGAV5RY4fygMhLFF2b5TLnOsDc3F_e7nh08Lwa96VVj35BwdUwp-aiz2uDJpwAI7TMMWi0w2iT2xBmp2y\
   J2A"

(** Signed with the RSA key for encryption. *)
let wrong_use =
  "eyJhbGciOiJSUzI1NiIsImtpZCI6ImZvci1lbmNyeXB0aW9uIiwidHlwIjoiSldUIn0.eyJpc3MiOiJodHRw\
   czovL2xvZ2luLmV4YW1wbGUuY29tIiwiYXVkIjpbImh0dHBzOi8vYXBpLmV4YW1wbGUuY29tIiwiaHR0cHM6\
   Ly9vdGhlci5leGFtcGxlLmNvbSJdLCJzdWIiOiJ1c2VyLTEiLCJpYXQiOjE4MDAwMDAwMDAsImV4cCI6MTgw\
   MDAwMzYwMH0.iyd81zj8TfpDP6NBcOFlvhDembbCmSvZrAuiyHq1wTqcqC6EF7T0ctRTaHZMq5vxdE_CtDcB\
   uTrSL0sD6hleWs8KuoApcq569Qpcfq7OpHwMioB5pND_sARNjkXA_FCErDhG5Mw1DSB2oRW2TNRq2-rCtk-s\
   PJ-Z_wNdrKu83-nmP370cZymfQr-oawq51QUmKUg6uFVsOugJMdxqe67Vv9SqsY_ry6R3e38d1IWfv95DSfO\
   KqbnF5vFhPBJB9p5T7nPolYTC3esH7Ah-hf_ISzXMQrVslduvESeF2rEIF2SxMZWXPBiyliuduMgmxRxAwTp\
   3oaWJSbfOdwwzpUQyQ"
