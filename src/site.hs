--------------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}

import BlogPost (blogPostCompiler, toThumbUrl)
import qualified Codec.Picture as JP
import qualified Codec.Picture.Jpg as Jpg
import qualified Codec.Picture.Metadata as Meta
import qualified Codec.Picture.Metadata.Exif as Exif
import qualified Codec.Picture.Types as JPT
import Control.Monad (filterM, forM_)
import qualified Data.ByteString.Lazy as LBS
import Data.List (intercalate, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import qualified Data.Text as T
import Data.Word (Word16, Word8)
import Hakyll
import Hakyll.Images (compressJpgCompiler, ensureFit, loadImage)
import Text.Pandoc.Highlighting (breezeDark, haddock, styleToCss)

config :: Configuration
config =
    defaultConfiguration
        { deployCommand = "rsync -rltvz _site/ ubuntu@danvonk.com:/home/user-data/www/default/"
        }

--------------------------------------------------------------------------------
main :: IO ()
main = hakyllWith config $ do
    -- Static content
    forM_
        [ "css/et-book/*"
        , "css/et-book/et-book-bold-line-figures/*"
        , "css/et-book/et-book-display-italic-old-style-figures/*"
        , "css/et-book/et-book-roman-line-figures/*"
        , "css/et-book/et-book-roman-old-style-figures/*"
        , "css/et-book/et-book-semi-bold-old-style-figures/*"
        , "js/**.js"
        , "images/**.png"
        , "images/**.svg"
        , "images/**.gif"
        , "fonts/*"
        , "static/*"
        ]
        $ \f -> match f $ do
            route idRoute
            compile copyFileCompiler

    -- Full-size compressed JPEGs (served when opening VenoBox full-resolution lightbox)
    let jpegPatterns = ["images/**.JPG", "images/**.jpg", "images/**.JPEG", "images/**.jpeg"]
    forM_ jpegPatterns $ \f -> match f $ do
        route idRoute
        compile $ loadImage >>= compressJpgCompiler 80

    -- HiDPI compressed thumbnails (served inline in posts, teasers, pinned carousel, and about page)
    forM_ jpegPatterns $ \f -> match f $ version "thumb" $ do
        route thumbRoute
        compile $ jpegThumbnailCompiler 1200 1200 80

    create ["css/code-style-light.css"] $ do
        route idRoute
        compile $ do
            makeItem $ styleToCss haddock
    create ["css/code-style-dark.css"] $ do
        route idRoute
        compile $ do
            makeItem $ styleToCss breezeDark

    match "gallery/*" $ do
        route idRoute
        compile $ do
            loadImage

    match "css/*" $ do
        route idRoute
        compile compressCssCompiler

    match "drafts/*" $ do
        tags <- buildTags "drafts/*" (fromCapture "tags/*.html")
        route $ setExtension "html"
        compile $ do
            let tagsCtx = tagsField "tags" tags <> postCtx
            blogPostCompiler
                >>= loadAndApplyTemplate "templates/post.html" tagsCtx
                >>= loadAndApplyTemplate "templates/default.html" pageCtx
                >>= relativizeUrls

    create ["pages/about.md", "pages/readinglist.md"] $ do
        route $ gsubRoute "pages/" (const "") `composeRoutes` setExtension "html"
        compile $
            pandocCompiler
                >>= loadAndApplyTemplate "templates/default.html" pageCtx
                >>= relativizeUrls

    tags <- buildTags "posts/*" (fromCapture "tags/*.html")
    let tagsCtx = tagsField "tags" tags <> postCtx

    -- Create a /tags/* page for each tag
    tagsRules tags $ \tag pattern -> do
        let title = "Posts tagged \'" ++ tag ++ "\'"
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll pattern
            let ctx =
                    constField "title" title
                        <> listField "posts" tagsCtx (return posts)
                        <> pageCtx
            makeItem ""
                >>= loadAndApplyTemplate "templates/tag.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls

    -- Create a page for each blog post
    match "posts/*" $ do
        route $ setExtension "html"
        compile $ do
            blogPostCompiler
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate "templates/post.html" tagsCtx
                >>= loadAndApplyTemplate "templates/default.html" tagsCtx
                >>= relativizeUrls

    -- Logic for paginated index pages
    let mkIndexIdentifier pageNr =
            if pageNr == 1
                then fromFilePath "index.html"
                else fromFilePath ("page/" ++ show pageNr ++ "/index.html")

    pag <- buildPaginateWith grouper "posts/*" mkIndexIdentifier
    paginateRules pag $ \pageNumber pattern -> do
        route idRoute
        compile $ do
            -- get all posts and filter for the pinned header
            allPosts <- recentFirst =<< loadAll "posts/*"
            pinned <- filterM (isPinnedPost . itemIdentifier) allPosts
            postsForPage <- recentFirst =<< loadAll pattern
            tagCloud <- renderTagChips (sortTagsBy (comparing $ Down . length . snd) tags)
            let paginateCtx = paginateContext pag pageNumber
            let indexCtx =
                    listField "posts" tagsCtx (return postsForPage)
                        <> listField "pinned" tagsCtx (return pinned)
                        <> constField "tagCloud" tagCloud
                        <> constField "title" "Home"
                        <> paginateCtx
                        <> pageCtx
            makeItem ""
                >>= loadAndApplyTemplate "templates/index.html" indexCtx
                >>= loadAndApplyTemplate "templates/default.html" indexCtx
                >>= relativizeUrls

    match "templates/*" $ compile templateBodyCompiler

--------------------------------------------------------------------------------

thumbRoute :: Routes
thumbRoute = customRoute $ \ident ->
    let p = toFilePath ident
     in case stripPrefix "images/" p of
            Just rest -> "images/thumbs/" ++ rest
            Nothing -> p

-- | Resize a JPEG to fit within (maxW x maxH) using hakyll-images's 'ensureFit',
-- apply physical EXIF orientation rotation so images with Orientation /= 1 are
-- always upright, and encode once at the given JPEG quality.
jpegThumbnailCompiler :: Int -> Int -> Word8 -> Compiler (Item LBS.ByteString)
jpegThumbnailCompiler maxW maxH quality = do
    item <- getResourceLBS
    let bs = LBS.toStrict (itemBody item)
    case JP.decodeImageWithMetadata bs of
        Left err -> fail $ "Failed to decode JPEG for thumbnail: " ++ err
        Right (dynImg, meta) -> do
            let ori = extractExifOrientation meta
                fitted = ensureFit maxW maxH dynImg
                rgb = orientRGB8 ori (JP.convertRGB8 fitted)
                ycbcr = JPT.convertImage rgb :: JP.Image JP.PixelYCbCr8
                encoded = Jpg.encodeJpegAtQuality quality ycbcr
            pure (itemSetBody encoded item)

extractExifOrientation :: Meta.Metadatas -> Word16
extractExifOrientation meta =
    case Meta.lookup (Meta.Exif Exif.TagOrientation) meta of
        Just (Exif.ExifShort n) -> n
        Just (Exif.ExifLong n) -> fromIntegral n
        _ -> 1

orientRGB8 :: Word16 -> JP.Image JP.PixelRGB8 -> JP.Image JP.PixelRGB8
orientRGB8 ori img =
    let w = JP.imageWidth img
        h = JP.imageHeight img
     in case ori of
            2 -> JP.generateImage (\x y -> JP.pixelAt img (w - 1 - x) y) w h
            3 -> JP.generateImage (\x y -> JP.pixelAt img (w - 1 - x) (h - 1 - y)) w h
            4 -> JP.generateImage (\x y -> JP.pixelAt img x (h - 1 - y)) w h
            5 -> JP.generateImage (\x y -> JP.pixelAt img y x) h w
            6 -> JP.generateImage (\x y -> JP.pixelAt img y (h - 1 - x)) h w
            7 -> JP.generateImage (\x y -> JP.pixelAt img (w - 1 - y) (h - 1 - x)) h w
            8 -> JP.generateImage (\x y -> JP.pixelAt img (w - 1 - y) x) h w
            _ -> img

thumbImageField :: String -> Context a
thumbImageField key = field key $ \item -> do
    mImg <- getMetadataField (itemIdentifier item) "image"
    case mImg of
        Just img -> pure (T.unpack (toThumbUrl (T.pack img)))
        Nothing -> noResult "No image metadata field"

pageCtx :: Context String
pageCtx =
    constField "copyright" "© 2026 Dan Vonk"
        <> defaultContext

postCtx :: Context String
postCtx =
    dateField "date" "%e %B, %Y"
        <> teaserField "teaser" "content"
        <> thumbImageField "thumbImage"
        <> pageCtx

-- Run sortRecentFirst on ids, and then liftM (paginateEvery 10) into it
grouper :: [Identifier] -> Rules [[Identifier]]
grouper = fmap (paginateEvery 8) . sortRecentFirst

isPinnedPost :: Identifier -> Compiler Bool
isPinnedPost i = do
    md <- getMetadata i
    pure $ fromMaybe "" (lookupString "pinned" md) == "true"

renderTagChips :: Tags -> Compiler String
renderTagChips =
    renderTags makeChip (intercalate "\n")
  where
    makeChip tag url count _ _ =
        "<a class=\"tag-chip\" href=\""
            ++ escapeHtml url
            ++ "\" rel=\"tag\"><span class=\"tag-name\">"
            ++ escapeHtml tag
            ++ "</span><span class=\"tag-count\">"
            ++ show count
            ++ "</span></a>"
