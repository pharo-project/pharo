"
I draw a `Text` on an Athens canvas, with its fonts, colors and backgrounds.
`AthensTextComposer` splits the text into lines and drawing commands, and `AthensTextRenderer` draws them. Each font answers in `glyphRendererOn:` the object that draws its characters.

## Interactions with other packages

*Depends on*: `Text-Core`, for the texts. I also extend the fonts of `FreeType`, `Fonts-Infrastructure` and `Graphics-Fonts`.

*Used by*: `Athens-Morphic` and `Athens-Examples`.
"
Class {
	#name : 'ManifestAthensText',
	#superclass : 'PackageManifest',
	#category : 'Athens-Text-Manifest',
	#package : 'Athens-Text',
	#tag : 'Manifest'
}
