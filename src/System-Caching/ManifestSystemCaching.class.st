"
I hold caches of a limited size, which compute and keep the values they do not have.

## Entry points

- `LRUCache` evicts the entries that were used the least recently.
- `TTLCache` also forgets the entries that are older than a given duration.
- `BlockClosure>>#memoized` answers a block that remembers its results.

```smalltalk
| cache |
cache := LRUCache new maximumWeight: 16; yourself.
cache at: 3 ifAbsentPut: [ :key | key squared ]
```

## Interactions with other packages

*Used by*: `Graphics-Canvas`, `Athens-Core`, `Morphic-Widgets`, Iceberg and Microdown.

## Extension points

Subclass `AbstractCache` for another eviction policy. `CacheWeight` computes the weight of the values, for a cache limited by something else than its number of entries.
"
Class {
	#name : 'ManifestSystemCaching',
	#superclass : 'PackageManifest',
	#category : 'System-Caching-Manifest',
	#package : 'System-Caching',
	#tag : 'Manifest'
}
