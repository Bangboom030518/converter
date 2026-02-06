module Main where

import Data.List (isSuffixOf)
import Options.Applicative
import System.Process (callProcess, proc)

data ImageFormat = Png | Webp | Jpeg

data VideoFormat = Mkv | Webm | Mp4

data AudioFormat = Mp3 | Opus | Wav

data FileFormat = Image ImageFormat | Video VideoFormat | Audio AudioFormat | Pdf

data File = File
  { path :: String,
    format :: FileFormat
  }

file :: String -> Maybe File
file path' = do
  format' <- getFileFormat path'
  return File {path = path', format = format'}

instance Show FileFormat where
  show Pdf = "pdf"
  show _ = "TODO"

type Converter = File -> File -> IO ()

data Error = FormatNotDetermined String | ConverterNotFound File File

instance Show Error where
  show (FormatNotDetermined path') = "Couldn't find the format of file '" ++ (show path') ++ "'"
  show (ConverterNotFound inputFile outputFile) = "Couldn't find converter from " ++ (show $ format inputFile) ++ " to " ++ (show $ format outputFile)

getFileFormat :: String -> Maybe FileFormat
getFileFormat path'
  | ".png" `isSuffixOf` path' = Just $ Image Png
  | ".webp" `isSuffixOf` path' = Just $ Image Png
  | ".jpg" `isSuffixOf` path' || ".jpeg" `isSuffixOf` path' = Just $ Image Jpeg
  | ".pdf" `isSuffixOf` path' = Just $ Pdf
  | otherwise = Nothing

ffmpeg :: Converter
ffmpeg inputFile outputFile = callProcess "ffmpeg" ["-i", path inputFile, path outputFile]

pandoc :: Converter
pandoc inputFile outputFile = do
  putStrLn "ffmpeg has converted the file (trust me bro)"

getConverter :: FileFormat -> FileFormat -> Maybe Converter
getConverter (Video _) (Video _) = Just ffmpeg
getConverter (Video _) (Audio _) = Just ffmpeg
getConverter (Audio _) (Audio _) = Just ffmpeg
getConverter (Image _) (Image _) = Just ffmpeg
getConverter _ _ = Nothing

convert :: String -> String -> Either Error (IO ())
convert inputPath outputPath = do
  inputFile <- maybe (Left $ FormatNotDetermined inputPath) Right (file inputPath)
  outputFile <- maybe (Left $ FormatNotDetermined outputPath) Right (file outputPath)
  converter' <- maybe (Left $ ConverterNotFound inputFile outputFile) Right (getConverter (format inputFile) (format outputFile))
  return $ converter' inputFile outputFile

data Arguments = Arguments
  { inputPath :: String,
    outputPath :: String
  }

parser :: Parser Arguments
parser =
  Arguments
    <$> argument
      str
      ( metavar "INPUT"
          <> help "Target for the greeting"
      )
    <*> argument
      str
      ( metavar "OUTPUT"
          <> help "Target for the greeting"
      )

main :: IO ()
main = do
  options <- execParser $ info (parser <**> helper) (fullDesc <> progDesc "Print a greeting for TARGET" <> header "hello - a test for optparse-applicative")
  case convert (inputPath options) (outputPath options) of
    Left error' -> putStrLn $ show error'
    Right io' -> io'
