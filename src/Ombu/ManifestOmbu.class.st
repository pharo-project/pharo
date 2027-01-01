"
I write objects in a file one after the other, and read them back: a small persistent log. I was made for `Epicea`, which records the changes of the code with me.

## Entry points

- `OmStore` is a list of entries. `OmFileStore` keeps them in a `.ombu` file, `OmBlockFileStore` reads a large one by blocks, and `OmMemoryStore` keeps them in memory.
- `OmSessionStore` changes of file at each session of the image.
- `OmEntry` holds an object with tags, and `OmReference` points to an entry, even in another store.

## Interactions with other packages

*Depends on*: `STON-Core`, the format of the files by default, and `Fuel-Core`, the other one.

*Used by*: `Epicea`, and `NewTools-Playground`.

## Extension points

`OmEntryReader` and `OmEntryWriter` are subclassed to add a format.
"
Class {
	#name : 'ManifestOmbu',
	#superclass : 'PackageManifest',
	#category : 'Ombu-Manifest',
	#package : 'Ombu',
	#tag : 'Manifest'
}
