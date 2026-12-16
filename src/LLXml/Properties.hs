-- | QuickCheck properties for LLXml modules (XML parsing + control system).
module LLXml.Properties
  ( llxmlProperties
  ) where

import Test.QuickCheck
import QCReplay (qcReplay)
import Data.IORef

import LLXml.XmlTree
import LLXml.Control
import LLCommon.LLSD (LLSD(..), asInteger)

-- ============================================================
-- XML Tree parser properties
-- ============================================================

prop_xmlParseSimple :: Bool
prop_xmlParseSimple =
  case parseXmlString "<root attr=\"val\">hello</root>" of
    Right node -> xmlName node == "root"
               && xmlContents node == "hello"
               && xmlAttr node "attr" == Just "val"
    Left _ -> False

prop_xmlParseNested :: Bool
prop_xmlParseNested =
  case parseXmlString "<root><child>text</child></root>" of
    Right node -> case xmlFirstChild node of
      Just child -> xmlName child == "child" && xmlContents child == "text"
      Nothing -> False
    Left _ -> False

prop_xmlParseSelfClose :: Bool
prop_xmlParseSelfClose =
  case parseXmlString "<root><empty/></root>" of
    Right node -> case xmlFirstChild node of
      Just child -> xmlName child == "empty" && xmlContents child == ""
      Nothing -> False
    Left _ -> False

prop_xmlEntities :: Bool
prop_xmlEntities =
  case parseXmlString "<r>&amp; &lt; &gt; &quot; &apos;</r>" of
    Right node -> xmlContents node == "& < > \" '"
    Left _ -> False

prop_xmlCDATA :: Bool
prop_xmlCDATA =
  case parseXmlString "<r><![CDATA[<raw>&stuff]]></r>" of
    Right node -> xmlContents node == "<raw>&stuff"
    Left _ -> False

prop_xmlMultiAttrs :: Bool
prop_xmlMultiAttrs =
  case parseXmlString "<tag a=\"1\" b=\"2\" c=\"3\"/>" of
    Right node -> xmlAttr node "a" == Just "1"
               && xmlAttr node "b" == Just "2"
               && xmlAttr node "c" == Just "3"
    Left _ -> False

prop_xmlTypedAttrs :: Bool
prop_xmlTypedAttrs =
  case parseXmlString "<tag num=\"42\" pi=\"3.14\" flag=\"true\"/>" of
    Right node -> xmlAttrS32 node "num" == Just 42
               && xmlAttrF32 node "pi" == Just 3.14
               && xmlAttrBool node "flag" == Just True
    Left _ -> False

prop_xmlChildByName :: Bool
prop_xmlChildByName =
  case parseXmlString "<root><a/><b/><c/><b/></root>" of
    Right node -> case xmlChildByName node "b" of
      Just _ -> length (xmlChildrenByName node "b") == 2
      Nothing -> False
    Left _ -> False

prop_xmlProlog :: Bool
prop_xmlProlog =
  case parseXmlString "<?xml version=\"1.0\"?>\n<root/>" of
    Right node -> xmlName node == "root"
    Left _ -> False

prop_xmlComments :: Bool
prop_xmlComments =
  case parseXmlString "<root><!-- comment --><child/></root>" of
    Right node -> length (xmlChildren node) == 1
    Left _ -> False

prop_xmlEmptyElement :: Bool
prop_xmlEmptyElement =
  case parseXmlString "<root></root>" of
    Right node -> xmlContents node == "" && null (xmlChildren node)
    Left _ -> False

prop_xmlNumericEntity :: Bool
prop_xmlNumericEntity =
  case parseXmlString "<r>&#65;&#x42;</r>" of
    Right node -> xmlContents node == "AB"
    Left _ -> False

-- ============================================================
-- Control system properties
-- ============================================================

prop_controlDeclareGet :: Property
prop_controlDeclareGet = ioProperty $ do
  cg <- newControlGroup "test_declare_get"
  _ <- declareBool cg "TestBool" True "test"
  val <- controlGetBool cg "TestBool"
  pure (val === True)

prop_controlSetGet :: Property
prop_controlSetGet = ioProperty $ do
  cg <- newControlGroup "test_set_get"
  _ <- declareS32 cg "TestInt" 0 "test"
  controlSetS32 cg "TestInt" 42
  val <- controlGetS32 cg "TestInt"
  pure (val === 42)

prop_controlExists :: Property
prop_controlExists = ioProperty $ do
  cg <- newControlGroup "test_exists"
  _ <- declareBool cg "Exists" False "test"
  e1 <- controlExists cg "Exists"
  e2 <- controlExists cg "DoesNotExist"
  pure (e1 === True .&&. e2 === False)

prop_controlResetDefaults :: Property
prop_controlResetDefaults = ioProperty $ do
  cg <- newControlGroup "test_reset"
  _ <- declareF32 cg "TestFloat" 1.0 "test"
  controlSetF32 cg "TestFloat" 99.0
  resetToDefaults cg
  val <- controlGetF32 cg "TestFloat"
  pure (val === 1.0)

prop_controlIsDefault :: Property
prop_controlIsDefault = ioProperty $ do
  cg <- newControlGroup "test_isdefault"
  cv <- declareString cg "TestStr" "hello" "test"
  d1 <- cvIsDefault cv
  controlSetString cg "TestStr" "world"
  d2 <- cvIsDefault cv
  pure (d1 === True .&&. d2 === False)

prop_controlSaveValue :: Property
prop_controlSaveValue = ioProperty $ do
  cg <- newControlGroup "test_saveval"
  cv <- declareS32 cg "TestSV" 10 "test"
  sv1 <- cvGetSaveValue cv
  controlSetS32 cg "TestSV" 20
  sv2 <- cvGetSaveValue cv
  pure (sv1 === LLSDInteger 10 .&&. sv2 === LLSDInteger 20)

prop_controlCallback :: Property
prop_controlCallback = ioProperty $ do
  cg <- newControlGroup "test_callback"
  cv <- declareBool cg "TestCB" False "test"
  fired <- newIORef False
  cvAddCommitCallback cv (\_ _ -> writeIORef fired True)
  controlSetBool cg "TestCB" True
  f <- readIORef fired
  pure (f === True)

prop_controlValidate :: Property
prop_controlValidate = ioProperty $ do
  cg <- newControlGroup "test_validate"
  cv <- declareS32 cg "TestVal" 5 "test"
  cvAddValidateCallback cv (\newVal -> pure (asInteger newVal < 100))
  -- Should succeed (50 < 100)
  controlSetS32 cg "TestVal" 50
  v1 <- controlGetS32 cg "TestVal"
  -- Should be rejected (200 >= 100)
  controlSetS32 cg "TestVal" 200
  v2 <- controlGetS32 cg "TestVal"
  pure (v1 === 50 .&&. v2 === 50)

prop_controlTypeRoundtrip :: Bool
prop_controlTypeRoundtrip = all check [minBound..maxBound]
  where check ct = controlTypeFromString (controlTypeToString ct) == Just ct

prop_controlRedeclare :: Property
prop_controlRedeclare = ioProperty $ do
  cg <- newControlGroup "test_redeclare"
  _ <- declareBool cg "TestRe" True "original"
  controlSetBool cg "TestRe" False
  -- Redeclare: should update default but preserve current value
  _ <- declareBool cg "TestRe" True "redeclared"
  val <- controlGetBool cg "TestRe"
  pure (val === False)

-- ============================================================
-- Collected properties
-- ============================================================

llxmlProperties :: IO Bool
llxmlProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  putStrLn "=== LLXml XML Parser Properties ==="
  r1 <- sequence
    [ qc "xml_parse_simple"      (property prop_xmlParseSimple)
    , qc "xml_parse_nested"      (property prop_xmlParseNested)
    , qc "xml_parse_self_close"  (property prop_xmlParseSelfClose)
    , qc "xml_entities"          (property prop_xmlEntities)
    , qc "xml_cdata"             (property prop_xmlCDATA)
    , qc "xml_multi_attrs"       (property prop_xmlMultiAttrs)
    , qc "xml_typed_attrs"       (property prop_xmlTypedAttrs)
    , qc "xml_child_by_name"     (property prop_xmlChildByName)
    , qc "xml_prolog"            (property prop_xmlProlog)
    , qc "xml_comments"          (property prop_xmlComments)
    , qc "xml_empty_element"     (property prop_xmlEmptyElement)
    , qc "xml_numeric_entity"    (property prop_xmlNumericEntity)
    ]
  putStrLn "=== LLXml Control Properties ==="
  r2 <- sequence
    [ qc "control_declare_get"    prop_controlDeclareGet
    , qc "control_set_get"        prop_controlSetGet
    , qc "control_exists"         prop_controlExists
    , qc "control_reset_defaults" prop_controlResetDefaults
    , qc "control_is_default"     prop_controlIsDefault
    , qc "control_save_value"     prop_controlSaveValue
    , qc "control_callback"       prop_controlCallback
    , qc "control_validate"       prop_controlValidate
    , qc "control_type_roundtrip" (property prop_controlTypeRoundtrip)
    , qc "control_redeclare"      prop_controlRedeclare
    ]
  pure (and r1 && and r2)
