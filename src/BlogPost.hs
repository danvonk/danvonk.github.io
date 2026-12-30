{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Filters for blog post compiler
module BlogPost
  ( usingVenoBox,
    defaultVenoBoxOptions,
    blogPostCompiler,
    toThumbUrl,
  )
where

import Control.Monad.State (State, evalState, get, put)
import Data.Char (isAlphaNum, isAscii)
import qualified Data.Text as T
import Hakyll
import Text.Pandoc.Builder (emptyCaption)
import Text.Pandoc.Definition (Block (..))
import Text.Pandoc.Highlighting
import Text.Pandoc.JSON
import Text.Pandoc.Options
import Text.Pandoc.SideNote (usingSideNotes)
import Text.Pandoc.Templates
import Text.Pandoc.Walk (walkM)

type MarginNote = State Int

data VenoBoxOptions = VenoBoxOptions
  { -- The CSS class to be used for the HTML <a> tag wrapping the image for VenoBox. It needs to be equal to the
    -- option set in the JS instantiation of the VenoBox object.
    galleryClass :: T.Text,
    -- The VenoBox gallery to be used. This sets data-gallery attribute in the <a> tag. If images have the same
    -- gallery, they can be scrolled through the lightbox gallery modal.
    defaultGallery :: T.Text
  }

defaultVenoBoxOptions :: VenoBoxOptions
defaultVenoBoxOptions =
  VenoBoxOptions
    { galleryClass = "image-gallery",
      defaultGallery = "gallery01"
    }

usingVenoBox :: VenoBoxOptions -> Pandoc -> Pandoc
usingVenoBox opts (Pandoc meta blocks) = Pandoc meta $ evalState (walkM (mkFigure opts) blocks) 0

toThumbUrl :: T.Text -> T.Text
toThumbUrl url =
  let pathPart = T.toLower (T.takeWhile (\c -> c /= '?' && c /= '#') url)
      isThumbExt = any (`T.isSuffixOf` pathPart) [".jpg", ".jpeg"]
   in if not isThumbExt
        then url
        else case T.stripPrefix "/images/" url of
          Just rest
            | "thumbs/" `T.isPrefixOf` rest -> url
            | otherwise -> "/images/thumbs/" <> rest
          Nothing -> case T.stripPrefix "images/" url of
            Just rest
              | "thumbs/" `T.isPrefixOf` rest -> "/" <> url
              | otherwise -> "/images/thumbs/" <> rest
            Nothing -> url

addAttrIfMissing :: T.Text -> T.Text -> [(T.Text, T.Text)] -> [(T.Text, T.Text)]
addAttrIfMissing key val attrsList =
  if any ((== key) . fst) attrsList
    then attrsList
    else attrsList ++ [(key, val)]

mkFigure :: VenoBoxOptions -> Block -> MarginNote Block
mkFigure opts (Plain [Image (ids, cls, kvs) inls target]) = do
  num <- get
  put (num + 1)
  let slug = T.filter (\c -> isAscii c && isAlphaNum c) (fst target)
  let mnId = "mn-" ++ T.unpack slug ++ "-" ++ show num
  let imgKvs = addAttrIfMissing "decoding" "async" (addAttrIfMissing "loading" "lazy" kvs)
  let imgAttrs = (ids, cls, imgKvs)
  let thumbTarget = (toThumbUrl (fst target), snd target)
  let checkBoxLabel = RawBlock "html" (T.pack $ "<label for=\"" ++ mnId ++ "\" class=\"margin-toggle\">&#8853;</label>")
  let checkBox = RawBlock "html" (T.pack $ "<input type=\"checkbox\" id=\"" ++ mnId ++ "\" class=\"margin-toggle\"/>")
  let marginBlocks =
        if T.null (snd target)
          then []
          else [checkBoxLabel, checkBox, captionDiv]
  pure $
    Figure
      nullAttr
      emptyCaption
      -- blocks contained in the figure:
      -- label and checkbox are for margin note toggle
      ( marginBlocks
          ++ [ -- wrap the image in a link for the lightbox. Pandoc uses snd target as the title attribute.
               -- Link points to full-resolution original; inner Image uses the compressed thumbnail.
               Plain
                 [ Link
                     (ids, galleryClass opts : cls, ("data-gall", defaultGallery opts) : kvs)
                     [Image imgAttrs inls thumbTarget]
                     target
                 ]
             ]
      )
  where
    -- make the div tag for the margin note
    captionAttr = (T.empty, ["marginnote"], [])
    captionDiv = Div captionAttr [Plain [Str (snd target)]]

-- otherwise the figure will be double-wrapped?
mkFigure _ (Figure _ _ [Figure a c bs]) = pure $ Figure a c bs
mkFigure _ x = pure x

blogPostCompiler :: Compiler (Item String)
blogPostCompiler =
  pandocCompilerWithTransform
    defaultHakyllReaderOptions
    defaultHakyllWriterOptions
      { writerHighlightStyle = Just haddock,
        writerTableOfContents = True,
        writerTOCDepth = 2
      }
    (usingSideNotes . usingVenoBox defaultVenoBoxOptions)
