"
I draw the characters of the FreeType fonts: I turn a glyph into a `GlyphForm`, with or without sub-pixel anti-aliasing, and copy it on a form.
I am the part of `FreeType` that knows `BitBlt` and `Form`. I add the drawing methods to `FreeTypeFont`, and a `FreeTypeFont` cannot draw without me.

*Extension point*: `FreeTypeGlyphRenderer` is subclassed to produce the glyphs in another way, as `FreeTypeSubPixelAntiAliasedGlyphRenderer` does.
"
Class {
	#name : 'ManifestFreeTypeGraphics',
	#superclass : 'PackageManifest',
	#category : 'FreeType-Graphics-Manifest',
	#package : 'FreeType-Graphics',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFreeTypeGraphics class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core')
]

{ #category : 'code-critics' }
ManifestFreeTypeGraphics class >> ruleLongMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FreeTypeGlyphRenderer #convert8to32:colorValue: #false)) #'2022-09-02T00:19:52.25468+02:00') #(#(#RGMethodDefinition #(#FreeTypeGlyphRenderer #renderGlyph:depth:subpixelPosition:font: #false)) #'2022-09-02T00:21:50.487906+02:00') )
]

{ #category : 'code-critics' }
ManifestFreeTypeGraphics class >> ruleUtilityMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#FreeTypeGlyphRenderer #convert8to32:colorValue: #false)) #'2022-09-02T00:19:55.654969+02:00') #(#(#RGMethodDefinition #(#FreeTypeGlyphRenderer #fixBytesForMono: #false)) #'2022-09-02T00:20:44.959596+02:00') #(#(#RGMethodDefinition #(#FreeTypeFont #displayLineGlyphOn:from:to: #false)) #'2022-09-02T00:22:10.387974+02:00') )
]
