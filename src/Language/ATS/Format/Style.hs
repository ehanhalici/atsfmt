-- | Yazım kararları. Liste kırma, @if@, atama biçimleri, 4 boşluk girinti ve 100
-- sütun genişlik @rustfmt@'ı izler; @case@ hizası ATS2 dağıtımının (@prelude@, @libats@)
-- ölçülen alışkanlıklarıdır.
module Language.ATS.Format.Style ( Style (..)
                                 , ColonSpacing (..)
                                 , Position (..)
                                 , NestedCase (..)
                                 , defaultStyle
                                 ) where

data ColonSpacing = ColonAfter -- ^ @x: t@
                  | ColonBoth  -- ^ @x : t@
                  | ColonNone  -- ^ @x:t@
                  deriving (Eq, Show)

data Position = Leading -- ^ satır başında
              | Trailing -- ^ satır sonunda
              deriving (Eq, Show)

data NestedCase = Block   -- ^ parantezler kendi satırında
                | Compact -- ^ @(case@ aynı satırda
                deriving (Eq, Show)

data Style = Style
    { maxWidth           :: Int
    , indentWidth        :: Int
    , blankUpper         :: Int
    , blankLower         :: Int
    , shortItemWidth     :: Int -- ^ bu genişliğe kadar sabitler satıra yan yana dizilir
    , blankGroups        :: Int -- ^ mantıksal bildirim grupları arasında en az
    , colonSpacing       :: ColonSpacing
    , spaceBeforeParams  :: Bool
    , spaceBeforeArgs    :: Bool
    , spaceArithmetic    :: Bool
    , commaStyle         :: Position
    , listFill           :: Bool
    , proofBarSameLine   :: Bool -- ^ @pf | x@ birlikte kalır
    , caseArmIndent      :: Int
    , caseOnNewLine      :: Bool
    , caseArmAfterOpener :: Int
    , singleLineCase     :: Bool
    , singleLineIf       :: Bool
    , singleLineFn       :: Bool
    , thenPosition       :: Position
    , ifOneLineWidth     :: Int -- ^ @if ... else ...@ bundan uzunsa kırılır
    , hangCalls          :: Bool -- ^ @= f(@ aynı satırda kalabilir
    , elseIfFlat         :: Bool
    , letOnSameLine      :: Bool
    , singleLineInEnd    :: Bool
    , nestedCase         :: NestedCase
    , datatypeOneLine    :: Bool
    , recordTypeOneLine  :: Bool -- ^ sığan kayıt tipi tek satırda
    , keywordOwnLine     :: Bool
    , whereBraceOwnLine  :: Bool
    , whereIndent        :: Maybe Int -- ^ 'Nothing': 'indentWidth' kadar
    , indentLocal        :: Bool
    } deriving (Eq, Show)

defaultStyle :: Style
defaultStyle = Style
    { maxWidth = 100
    , indentWidth = 4
    , blankUpper = 1
    , blankLower = 0
    , shortItemWidth = 10
    , blankGroups = 1
    , colonSpacing = ColonAfter
    , spaceBeforeParams = False
    , spaceBeforeArgs = False
    , spaceArithmetic = True
    , commaStyle = Trailing
    , listFill = False
    , proofBarSameLine = True
    , caseArmIndent = 0
    , caseOnNewLine = True
    , caseArmAfterOpener = 0
    , singleLineCase = False
    , singleLineIf = True
    , singleLineFn = True
    , thenPosition = Trailing
    , ifOneLineWidth = 50
    , hangCalls = True
    , elseIfFlat = True
    , letOnSameLine = True
    , singleLineInEnd = False
    , nestedCase = Block
    , datatypeOneLine = False
    , recordTypeOneLine = False
    , keywordOwnLine = False
    , whereBraceOwnLine = True
    , whereIndent = Nothing
    , indentLocal = True
    }
