module SharedLogic.Allocator.Jobs.Settlement.Lua where

import qualified Data.ByteString.Char8 as B
import Kernel.Prelude

-- | Atomically increments a counter key ONLY if it already exists.
--
--   Prevents the race condition where Redis restarts and the key is lost:
--     GET → Just 500 → (Redis restart, key lost) → INCR → creates at 0 → returns 1
--
--   With this script the INCR never fires on a missing key; the caller
--   falls back to DB-seeded initialisation instead.
--
--   KEYS:
--     [ counterKey ]
--
--   ARGV: (none)
--
--   Returns:
--     Integer (new counter value) → key existed, INCR succeeded
--     nil                         → key missing, caller must re-seed from DB
incrIfExistsScript :: B.ByteString
incrIfExistsScript =
  B.pack $
    unlines
      [ "if redis.call('EXISTS', KEYS[1]) == 1 then",
        "  return redis.call('INCR', KEYS[1])",
        "else",
        "  return nil",
        "end"
      ]

-- | Compare-and-delete: deletes the key ONLY if its current value equals
--   the supplied token. Used to guarantee the category-claim release only
--   nukes a claim this exact job owns.
--
--   Prevents the classic distributed-lock bug where job-A's expired claim is
--   re-acquired by job-B, and job-A's late `finally` DEL would otherwise
--   delete job-B's fresh claim (opening the door to concurrent SAP posts).
--
--   KEYS:
--     [ claimKey ]
--
--   ARGV:
--     [ token ]
--
--   Returns:
--     Integer 1 → key value matched token, DEL succeeded
--     Integer 0 → key missing or token mismatch, nothing done
cmpAndDelScript :: B.ByteString
cmpAndDelScript =
  B.pack $
    unlines
      [ "if redis.call('GET', KEYS[1]) == ARGV[1] then",
        "  return redis.call('DEL', KEYS[1])",
        "else",
        "  return 0",
        "end"
      ]

cmpAndExpireScript :: B.ByteString
cmpAndExpireScript =
  B.pack $
    unlines
      [ "if redis.call('GET', KEYS[1]) == ARGV[1] then",
        "  return redis.call('EXPIRE', KEYS[1], ARGV[2])",
        "else",
        "  return 0",
        "end"
      ]
