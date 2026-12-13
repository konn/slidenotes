module Slidenotes.Server.PDFSpec
  ( test_pdf
  )
where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Base64 qualified as B64
import Data.Text.Encoding qualified as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Slidenotes.Server.PDF (parseCdpPdfResult)

test_pdf :: TestTree
test_pdf =
  testGroup
    "Slidenotes.Server.PDF"
    [ testCase "decodes base64 PDF payload from CDP Page.printToPDF response" $ do
        let samplePdf = "%PDF-1.4\n%%EOF\n"
            b64 = TE.decodeUtf8 (B64.encode samplePdf)
            resp =
              Aeson.encode $
                Aeson.object
                  [ "id" .= (999 :: Int)
                  , "result" .= Aeson.object ["data" .= b64]
                  ]
        parseCdpPdfResult 999 resp @?= Right samplePdf
    ]
