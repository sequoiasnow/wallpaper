{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified System.Directory as Dir
import qualified Data.List as L
import System.FilePath (splitExtension)


imageMarkdown :: Text -> Text
imageMarkdown file =
  let prettyName = T.unwords
                 . filter (\w -> T.length w > 0)
                 . map T.toTitle
                 . T.words
                 . T.replace "-" " "
                 . T.replace "_" " "
                 $ T.takeWhile ('.' /=)
                 file
  in T.intercalate "\n" [ "### " <> mdLink file prettyName
                        , mdImage file prettyName
                        ]


getImages :: IO [Text]
getImages = map T.pack . L.sort . filter isImage <$> Dir.listDirectory "."
  where
    isImage :: String -> Bool
    isImage file =
      snd (splitExtension file) `elem` [".webp", ".jpg", ".jpeg", ".png", ".tiff", ".heic"]

main :: IO ()
main = do
  images <- getImages
  let gen = T.intercalate "\n\n\n" . map imageMarkdown $ images
  (keepMD, _) <- T.breakOn "---" <$> T.readFile "README.md"
  T.writeFile "README.md" (keepMD <> "---\n\n" <> gen)
  T.putStrLn $ "Generated " <> T.pack (show $ length images) <> " image links"


-- Utility funcs
mdLink :: Text -> Text -> Text
mdLink file name = "[" <> name <> "]" <> "(" <> file <> ")"

mdImage :: Text -> Text -> Text
mdImage file alt = "!" <> mdLink file alt

