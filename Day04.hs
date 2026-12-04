import Data.List
import Test.Hspec

needed :: String -> Int
needed barcode = head $ filter fits candidates
    where letters = nub barcode \\ "?"
          candidates = [max 1 (length letters) .. length barcode]
          places n l = nub $ map (`mod` n) $ elemIndices l barcode
          claims n = concatMap (places n) letters
          fits n = sort (claims n) == nub (sort $ claims n)

part1 :: [String] -> Int
part1 = sum . map needed

part2 :: [String] -> Int
part2 = needed . concat

main = do
    barcodes <- lines <$> readFile "day04.txt"
    print $ part1 barcodes
    print $ part2 barcodes

test :: IO ()
test = hspec $ do
  describe "Sample barcodes" $ do
    it "should give the expected outputs for part 1" $ do
        needed "rgbrgbrgbr" `shouldBe` 3
        needed "?rv" `shouldBe` 2
        needed "o??v???y" `shouldBe` 5
        needed "??bg?v??" `shouldBe` 4
        needed "??b?????" `shouldBe` 1
        needed "???" `shouldBe` 1
        -- from my input
        needed "?vv??b??" `shouldBe` 5
        needed "ryv?????" `shouldBe` 3
  describe "Sample barcodes" $ do
    it "should give the expected outputs for part 2" $ do
        needed "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" `shouldBe` 16
