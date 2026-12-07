module RsaPublicKey (tests) where

import qualified Crypto.PubKey.RSA as RSA
import qualified Data.ByteString as B
import           Data.Either (isLeft)
import           Database.MySQL.Connection (parseRSAPublicKey)
import           Test.Tasty
import           Test.Tasty.HUnit

-- | The public key of test/cert/server-cert.pem, in the form a server sends
-- it during caching_sha2_password full authentication:
-- @openssl x509 -in test/cert/server-cert.pem -pubkey -noout@
serverPublicKeyPem :: B.ByteString
serverPublicKeyPem = B.intercalate "\n"
    [ "-----BEGIN PUBLIC KEY-----"
    , "MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAwg91pa4W8/vmd+tCbr7F"
    , "wzPwjKrohiVPV0gN+YOZcO5yBLDWCszlt3Rrk80y6P2QsNNOh+3i1SGZ9AGVUgUp"
    , "5LXhLzh1HZ+ehN11bwhgcQXW021a0/toQwpVYNt9NdNkmC6jcMB9XzghlZ6u+LB0"
    , "gPOhUS5bfrhbmQqX5Wl7Gepc/3TVgD+C8LtmwNOWCQJ95sRJK5ccW7Cy+F/jCqVD"
    , "IFkXnfnspGhU2PBvqV5iWTy2G5b+VcviZubGwbiKlBJRZHx7R06XQr2oXtoXDpg3"
    , "BnipqEmr9pKJRW9caL+7TlwgvQ3YX7jTyxNChgFgS7vJzA5pO2qTiN91OvuDgkvF"
    , "5wIDAQAB"
    , "-----END PUBLIC KEY-----"
    , ""
    ]

-- | What @openssl rsa -pubin -noout -modulus@ prints for that key.
serverModulus :: Integer
serverModulus = 0xC20F75A5AE16F3FBE677EB426EBEC5C333F08CAAE886254F57480DF9839970EE7204B0D60ACCE5B7746B93CD32E8FD90B0D34E87EDE2D52199F40195520529E4B5E12F38751D9F9E84DD756F08607105D6D36D5AD3FB68430A5560DB7D35D364982EA370C07D5F3821959EAEF8B07480F3A1512E5B7EB85B990A97E5697B19EA5CFF74D5803F82F0BB66C0D39609027DE6C4492B971C5BB0B2F85FE30AA5432059179DF9ECA46854D8F06FA95E62593CB61B96FE55CBE266E6C6C1B88A941251647C7B474E9742BDA85EDA170E98370678A9A849ABF69289456F5C68BFBB4E5C20BD0DD85FB8D3CB13428601604BBBC9CC0E693B6A9388DF753AFB83824BC5E7

-- | A well-formed PEM whose body is cut off inside the key's DER encoding.
truncatedPublicKeyPem :: B.ByteString
truncatedPublicKeyPem = B.intercalate "\n"
    [ "-----BEGIN PUBLIC KEY-----"
    , "MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAwg91pa4W8/vmd+tCbr7F"
    , "-----END PUBLIC KEY-----"
    , ""
    ]

tests :: TestTree
tests = testGroup "RSA public key of caching_sha2_password"
    [ testCase "the server's PEM key parses to openssl's modulus and exponent" $
        case parseRSAPublicKey serverPublicKeyPem of
            Left problem -> assertFailure problem
            Right key -> do
                assertEqual "modulus" serverModulus (RSA.public_n key)
                assertEqual "exponent" 65537 (RSA.public_e key)
                assertEqual "size in bytes" 256 (RSA.public_size key)

    , testCase "a key cut off inside its DER encoding is refused" $
        assertBool "expected a Left" (isLeft (parseRSAPublicKey truncatedPublicKeyPem))

    , testCase "input without a PEM section is refused" $
        assertBool "expected a Left" (isLeft (parseRSAPublicKey "not a key"))
    ]
