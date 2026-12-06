import Base
import ../../bend/hash.bend as hash
import ../../bend/http.bend as http

law pending_has_no_block_hash:
  {http.Json.tx.block(None{}) == "" : String}

law included_uses_the_given_block_hash:
  for h: hash.Hash
  {http.Json.tx.block(Some{h}) == http.Json.hash("block_hash", h) : String}

def pending_has_no_block_hash():
  {==}

def included_uses_the_given_block_hash(h):
  {==}
