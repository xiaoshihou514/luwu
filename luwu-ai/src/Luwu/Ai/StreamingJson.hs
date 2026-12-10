{- | 分片到达的 JSON 文本的增量、宽容解析，以及建立在其上的一次工具调用的参数流。

对应上游 pi-ai 的 streaming-json.ts。上游的 append() 同时返回这一片造成的变更（JsonChange），luwu 用不
到，没有移植。

每片文本只读一遍，所以一个流的代价与文本长度成线性关系。@snapshotOf@ 给出目前已读文本的值，返回之后
不会再变。不完整文本的读法：

  * 未结束的字符串显示已读到的字符；未结束的转义先扣住，读全了才显示。
  * 未结束的容器显示已读到的成员与元素；键或值尚未开始的成员被省略。
  * 未结束的字面量是 @true@、@false@、@null@ 的前缀时显示其值；未结束的数字在已读数字构成数字时显示
    其值（没有数字的指数被忽略）；超过 64 个字符的未结束标量不显示。

残缺文本宽容处理：字符串内的原始控制字符保留，非法转义保持字面文本，缺失逗号与冒号被容忍，非法位置
的值与未知单词被丢弃，根值之后的文本被忽略，容器外的多余闭合符被忽略。解析器从不抛异常。需要完整文本
的准确值时另外解析一次，见 "Luwu.Ai.JsonRepair"。

上游在可变对象上给出不可变快照，靠复制开放路径、再用信用额度限制复制的次数。这里的容器是持久数据结构：
对象沿开放路径各加一层，不必复制。但数组的快照是一个定长向量，内容一变就得整体重建，所以额度机制保留
给这一部分：每读入一片文本积累与片长成正比的额度，额度付不起开放路径的物化代价时，@snapshotOf@ 继续
给出上一份快照。于是一个一直开着的大数组（上万个元素）或者很深的嵌套，其预览会略落后于文本，而任何
输入都不会让总代价超线性。

数字的值与 aeson 解析同一串数字得到的一致：不丢精度，也没有负零与无穷大。
-}
module Luwu.Ai.StreamingJson (
  -- * 增量解析
  StreamingJsonParser,
  newStreamingJsonParser,
  appendText,
  snapshotOf,

  -- * 工具参数流
  ToolCallArgumentsStream,
  newToolCallArgumentsStream,
  appendArguments,
  replaceArguments,
  finishArguments,
  argumentsText,
) where

import Data.Aeson (Value (..), eitherDecodeStrictText)
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (chr, digitToInt, isDigit, isHexDigit)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Exts (fromList)
import Luwu.Ai.Json (JsonObject, JsonValue, emptyObject)
import Luwu.Ai.JsonRepair (parseToolCallArguments)
import Prelude

-- | 值在父容器里的位置。
data Slot = RootSlot | MemberSlot !Key | ElementSlot

-- | 对象接下来期待什么。
data Phase = ExpectKey | ExpectColon | ExpectValue | ExpectComma
  deriving (Eq)

-- | 增量、宽容的 JSON 解析器；读法与代价见模块说明。
data StreamingJsonParser = StreamingJsonParser
  { rootValue :: Maybe JsonValue
  -- ^ 已结束的根值；根容器还开着时为 Nothing
  , finished :: !Bool
  -- ^ 根值已结束，其后的文本被忽略
  , stack :: ![Frame]
  -- ^ 开放容器，最内层在前
  , openString :: !(Maybe OpenString)
  , openScalar :: !(Maybe OpenScalar)
  , pathCost :: !Int
  -- ^ 物化开放路径的代价
  , credit :: !Int
  -- ^ 还没花掉的额度
  , dirty :: !Bool
  -- ^ 上一份快照之后值变过
  , snapshot :: Maybe JsonValue
  -- ^ 惰性：消费者读到时才沿开放路径物化
  }

-- | 开着的对象或数组。
data Frame = Frame
  { frameSlot :: Maybe Slot
  -- ^ 容器自己的位置；Nothing 时整个容器读掉但丢弃
  , frameBody :: FrameBody
  }

data FrameBody
  = -- | 对象：已结束的成员、最后读到的键（下一个成员值的去处）、接下来期待什么。
    ObjectMembers JsonObject (Maybe Key) Phase
  | -- | 数组：已结束的元素（最新的在前）、已计数的元素个数、末尾的元素是否还开着（已计数，还没进入列表）。
    ArrayElements ![JsonValue] !Int !Bool

-- | 未结束的字符串。
data OpenString = OpenString
  { stringTarget :: StringTarget
  , stringSlot :: Maybe Slot
  , chunks :: ![Text]
  -- ^ 已解码的内容，最新的一片在前
  , escape :: Escape
  , pendingHigh :: Maybe Int
  -- ^ 刚读到的高代理项转义，等它的低半边
  }

data StringTarget = KeyString | ValueString

-- | 读了一半的转义。
data Escape
  = NoEscape
  | AfterBackslash
  | InUnicodeEscape !Text

-- | 未结束的数字或字面量。
data OpenScalar = OpenScalar
  { scalarSlot :: Maybe Slot
  , scalarChunks :: ![Text]
  -- ^ 已读到的字符，最新的一片在前
  , scalarLength :: !Int
  }

-- | 每读入一片文本积累的额度，以及每个字符另加的额度。固定的那一部分让小文档的每份快照都是新的。
creditPerAppend, creditPerCharacter :: Int
creditPerAppend = 256
creditPerCharacter = 8

-- | 更长的未结束标量不显示，快照就不必解析它。
maxPendingScalarLength :: Int
maxPendingScalarLength = 64

-- | 还没有读入文本的解析器。
newStreamingJsonParser :: StreamingJsonParser
newStreamingJsonParser =
  StreamingJsonParser
    { rootValue = Nothing
    , finished = False
    , stack = []
    , openString = Nothing
    , openScalar = Nothing
    , pathCost = 0
    , credit = 0
    , dirty = False
    , snapshot = Nothing
    }

-- | 读入下一片文本。
appendText :: Text -> StreamingJsonParser -> StreamingJsonParser
appendText text parser =
  refreshSnapshot
    ( readText
        text
        parser{credit = parser.credit + creditPerAppend + creditPerCharacter * T.length text}
    )

-- | 目前为止的值；值尚未开始时为 Nothing。
snapshotOf :: StreamingJsonParser -> Maybe JsonValue
snapshotOf parser = parser.snapshot

{- | 一次工具调用的参数流：记下原始文本供结束时做一次完整解析，流式过程中给出部分参数。

提供方在自己对流的状态里为每次调用保留一个，不把它放到内容块上，原始文本因此不会进入部分消息和
对话记录。
-}
data ToolCallArgumentsStream = ToolCallArgumentsStream
  { textChunks :: ![Text]
  -- ^ 收到的原文，最新的一片在前
  , textLength :: !Int
  , argumentParser :: StreamingJsonParser
  }

-- | 新的参数流。
newToolCallArgumentsStream :: ToolCallArgumentsStream
newToolCallArgumentsStream = ToolCallArgumentsStream [] 0 newStreamingJsonParser

-- | 追加一片参数文本，返回部分参数。
appendArguments :: Text -> ToolCallArgumentsStream -> (ToolCallArgumentsStream, JsonObject)
appendArguments delta stream = (stream', partialArguments stream')
 where
  stream' =
    ToolCallArgumentsStream
      { textChunks = if T.null delta then stream.textChunks else delta : stream.textChunks
      , textLength = stream.textLength + T.length delta
      , argumentParser = appendText delta stream.argumentParser
      }

{- | 用提供方给出的完整参数文本取代目前的文本，返回 text 的部分参数。

text 接续目前的文本时，还返回缺的那一片；否则从头开始读，这时不缺什么。两种情况都返回 text 的部分参数。
-}
replaceArguments :: Text -> ToolCallArgumentsStream -> (Maybe Text, ToolCallArgumentsStream, JsonObject)
replaceArguments text stream
  | startsWith text (reverse stream.textChunks)
  , delta <- T.drop stream.textLength text =
      if T.null delta
        then (Just delta, stream, partialArguments stream)
        else let (stream', arguments) = appendArguments delta stream in (Just delta, stream', arguments)
  | otherwise =
      let (stream', arguments) = appendArguments text newToolCallArgumentsStream
       in (Nothing, stream', arguments)

-- | 调用结束时的最终参数：对完整文本做一次真正的解析，残缺的参数在这里被报告。
finishArguments :: ToolCallArgumentsStream -> (JsonObject, Maybe Text)
finishArguments stream = parseToolCallArguments (Just (argumentsText stream))

-- | 目前收到的原文，读到时才拼接。
argumentsText :: ToolCallArgumentsStream -> Text
argumentsText stream = T.concat (reverse stream.textChunks)

-- | 部分参数：工具参数是对象，其他类型的部分值显示为还没有参数。
partialArguments :: ToolCallArgumentsStream -> JsonObject
partialArguments stream = case snapshotOf stream.argumentParser of
  Just (Object members) -> members
  _ -> emptyObject

-- | text 是否以这些片按先后拼接成的文本开头。逐片比较，不把原文拼出来。
startsWith :: Text -> [Text] -> Bool
startsWith full chunks = go full chunks
 where
  go _ [] = True
  go text (chunk : rest) = chunk `T.isPrefixOf` text && go (T.drop (T.length chunk) text) rest

-- | 读一片文本，直到用完或者根值结束。
readText :: Text -> StreamingJsonParser -> StreamingJsonParser
readText text parser
  | parser.finished || T.null text = parser
  | Just string <- parser.openString = case readString string text parser of
      (parser', rest) -> readText rest parser'
  | Just scalar <- parser.openScalar = case readScalar scalar text parser of
      (parser', rest) -> readText rest parser'
  | Just (char, rest) <- T.uncons text = readText rest (structural char parser)
  | otherwise = parser

-- | 处理字符串之外的一个字符。
structural :: Char -> StreamingJsonParser -> StreamingJsonParser
structural char parser = case char of
  '{' -> openContainer (ObjectMembers emptyObject Nothing ExpectKey) parser
  '[' -> openContainer (ArrayElements [] 0 False) parser
  '}' -> closeContainer parser
  ']' -> closeContainer parser
  ':' -> alterTop (alterBody afterColon) parser
  ',' -> alterTop (alterBody (setPhase ExpectKey)) parser
  '"' -> startString parser
  _
    | isJsonSpace char -> parser
    | otherwise ->
        let slot = valueSlot parser
         in parser
              { openScalar = Just OpenScalar{scalarSlot = slot, scalarChunks = [T.singleton char], scalarLength = 1}
              , dirty = parser.dirty || isJust slot
              }

-- | JSON 里无足轻重的空白。
isJsonSpace :: Char -> Bool
isJsonSpace char = char == ' ' || char == '\t' || char == '\n' || char == '\r'

-- | 结束数字或字面量的字符。
isDelimiter :: Char -> Bool
isDelimiter char = isJsonSpace char || char `elem` (",:{}[]\"" :: String)

-- | 开始读一个字符串。对象里期待键的位置（成员之间也算）上是键；其余位置上是值，一开头就占住位置。
startString :: StreamingJsonParser -> StreamingJsonParser
startString parser = case parser.stack of
  (frame : _)
    | ObjectMembers _ _ phase <- frame.frameBody
    , phase == ExpectKey || phase == ExpectComma ->
        parser{openString = Just (open KeyString Nothing)}
  _ -> let slot = valueSlot parser in account slot parser{openString = Just (open ValueString slot)}
 where
  open target slot =
    OpenString
      { stringTarget = target
      , stringSlot = slot
      , chunks = []
      , escape = NoEscape
      , pendingHigh = Nothing
      }

-- | 现在开始的值放在哪里；这个位置不放值时为 Nothing。
valueSlot :: StreamingJsonParser -> Maybe Slot
valueSlot parser = case parser.stack of
  [] -> if isJust parser.rootValue then Nothing else Just RootSlot
  (frame : _) -> case frame.frameBody of
    ArrayElements{} -> Just ElementSlot
    ObjectMembers _ memberKey phase
      -- 缺冒号被容忍：{"a" 1} 读作 {"a": 1}。
      | phase == ExpectValue || phase == ExpectColon
      , Just key <- memberKey ->
          Just (MemberSlot key)
      | otherwise -> Nothing

-- | 开一个容器：先在父容器里占住位置，再压进开放路径。
openContainer :: FrameBody -> StreamingJsonParser -> StreamingJsonParser
openContainer body parser =
  let slot = valueSlot parser
      parser' = account slot parser
      frame = Frame{frameSlot = slot, frameBody = body}
   in parser'{stack = frame : parser'.stack, pathCost = parser'.pathCost + 1}

-- | 闭合最内层的容器，不区分闭合符的种类；容器外的多余闭合符被忽略。
closeContainer :: StreamingJsonParser -> StreamingJsonParser
closeContainer parser = case parser.stack of
  [] -> parser
  (frame : rest) ->
    valueEnded
      $ place frame.frameSlot (frameValue frame.frameBody)
      $ parser{stack = rest, pathCost = parser.pathCost - frameCost frame.frameBody, dirty = True}

-- | 最内层容器里的一个值结束了。没有容器时根值结束，其后的文本被忽略。
valueEnded :: StreamingJsonParser -> StreamingJsonParser
valueEnded parser = case parser.stack of
  [] -> parser{finished = isJust parser.rootValue}
  _ -> alterTop (alterBody (setPhase ExpectComma)) parser

-- | 值开始占住槽位：快照过期；数组的开放路径多出一个要物化的元素。
account :: Maybe Slot -> StreamingJsonParser -> StreamingJsonParser
account Nothing parser = parser
account (Just slot) parser = case slot of
  ElementSlot ->
    (alterTop (alterBody openingElement) parser){pathCost = parser.pathCost + 1, dirty = True}
  _ -> parser{dirty = True}

-- | 把结束的值放进它的槽位。
place :: Maybe Slot -> JsonValue -> StreamingJsonParser -> StreamingJsonParser
place Nothing _ parser = parser
place (Just RootSlot) value parser = parser{rootValue = Just value, dirty = True}
place (Just slot) value parser = (alterTop (alterBody (setSlot slot value)) parser){dirty = True}

-- | 把值放进容器的槽位：对象的成员，或者数组末尾开着的那个元素。
setSlot :: Slot -> JsonValue -> FrameBody -> FrameBody
setSlot (MemberSlot key) value (ObjectMembers members objectKey phase) =
  ObjectMembers (KeyMap.insert key value members) objectKey phase
setSlot ElementSlot value (ArrayElements elements count _) =
  ArrayElements (value : elements) (count + 1) False
setSlot _ _ body = body

-- | 对象进入给定的相位；数组没有相位，不变。
setPhase :: Phase -> FrameBody -> FrameBody
setPhase phase (ObjectMembers members key _) = ObjectMembers members key phase
setPhase _ body = body

-- | 冒号：键之后进入值的位置。其他位置的冒号不起作用。
afterColon :: FrameBody -> FrameBody
afterColon (ObjectMembers members key ExpectColon) = ObjectMembers members key ExpectValue
afterColon body = body

-- | 结束的键成为下一个成员值的去处，接着期待冒号。
withKey :: Key -> FrameBody -> FrameBody
withKey key (ObjectMembers members _ _) = ObjectMembers members (Just key) ExpectColon
withKey _ body = body

-- | 末尾的元素开始占位。
openingElement :: FrameBody -> FrameBody
openingElement (ArrayElements elements count _) = ArrayElements elements count True
openingElement body = body

-- | 改最内层的容器；没有开放容器时不变。
alterTop :: (Frame -> Frame) -> StreamingJsonParser -> StreamingJsonParser
alterTop change parser = case parser.stack of
  [] -> parser
  (frame : rest) -> parser{stack = change frame : rest}

alterBody :: (FrameBody -> FrameBody) -> Frame -> Frame
alterBody change frame = frame{frameBody = change frame.frameBody}

-- | 容器截至目前的值。
frameValue :: FrameBody -> JsonValue
frameValue (ObjectMembers members _ _) = Object members
frameValue (ArrayElements elements _ _) = Array (fromList (reverse elements))

-- | 物化一个开放容器的代价。数组要整体重建，代价是元素个数；对象只是在共享的键表上加一层。
frameCost :: FrameBody -> Int
frameCost ObjectMembers{} = 1
frameCost (ArrayElements _ elementCount openElement) = elementCount + fromEnum openElement + 1

-- | 读数字或字面量的后续字符直到分隔符；分隔符本身留给下一轮。
readScalar :: OpenScalar -> Text -> StreamingJsonParser -> (StreamingJsonParser, Text)
readScalar scalar text parser =
  let (run, rest) = T.break isDelimiter text
      scalar' =
        if T.null run
          then scalar
          else
            scalar
              { scalarChunks = run : scalar.scalarChunks
              , scalarLength = scalar.scalarLength + T.length run
              }
      parser' = parser{openScalar = Just scalar', dirty = parser.dirty || (not (T.null run) && isJust scalar'.scalarSlot)}
   in if T.null rest then (parser', rest) else (endScalar scalar' parser', rest)

-- | 分隔符结束了数字或字面量。是数字、true、false、null 之一才成为值，其余被丢弃。
endScalar :: OpenScalar -> StreamingJsonParser -> StreamingJsonParser
endScalar scalar parser = case scalarValue (scalarText scalar) of
  Just value ->
    valueEnded (place scalar.scalarSlot value (account scalar.scalarSlot parser{openScalar = Nothing}))
  Nothing -> valueEnded parser{openScalar = Nothing}

scalarText :: OpenScalar -> Text
scalarText scalar = T.concat (reverse scalar.scalarChunks)

-- | 读字符串内容的后续字符直到结束引号；引号之后的文本留给下一轮。
readString :: OpenString -> Text -> StreamingJsonParser -> (StreamingJsonParser, Text)
readString string text parser = case string.escape of
  NoEscape ->
    let (run, rest) = T.break isQuoteOrBackslash text
        (string', parser') = appendString run (string, parser)
     in case T.uncons rest of
          Nothing -> (parser'{openString = Just string'}, rest)
          Just ('"', rest') -> (endString string' parser', rest')
          -- T.break 保证 rest 以引号或反斜杠开头，所以这里只能是反斜杠。
          Just (_, rest') -> afterBackslash string' rest' parser'
  -- 转义跨过片段边界：从片段开头的字符继续。
  _ -> case T.uncons text of
    Just (char, rest) -> escapeChar string char rest parser
    Nothing -> (parser, text)

isQuoteOrBackslash :: Char -> Bool
isQuoteOrBackslash char = char == '"' || char == '\\'

-- | 反斜杠之后：片段在这里用完就把转义扣到下一片，否则接着读转义的下一个字符。
afterBackslash :: OpenString -> Text -> StreamingJsonParser -> (StreamingJsonParser, Text)
afterBackslash string rest parser = case T.uncons rest of
  Nothing -> (parser{openString = Just string{escape = AfterBackslash}}, rest)
  Just (char, rest') -> escapeChar string{escape = AfterBackslash} char rest' parser

-- | 在转义里读下一个字符。字符属于转义时转义前进，可能就此读全；不属于时它按普通的字符串字符重读。
escapeChar :: OpenString -> Char -> Text -> StreamingJsonParser -> (StreamingJsonParser, Text)
escapeChar string char rest parser = case continueEscape string char of
  (string', True) -> continue string' rest parser
  (string', False) -> case char of
    '"' -> (endString string' parser, rest)
    '\\' -> afterBackslash string' rest parser
    _ -> case appendString (T.singleton char) (string', parser) of
      (string'', parser') -> continue string'' rest parser'
 where
  -- 片段可能在这里用完：把更新后的字符串状态写回解析器，下一片才能接着读。
  continue open remaining state = readString open remaining (touch open state{openString = Just open})

{- | 转义的下一个字符。返回更新后的字符串，以及这个字符是否属于转义。不属于时转义已经结束：非法转义的
反斜杠保持字面文本，@\\u@ 后面凑不满四位也保持字面文本，与 repairJson 的读法一致。
-}
continueEscape :: OpenString -> Char -> (OpenString, Bool)
continueEscape string char = case string.escape of
  AfterBackslash
    | Just decoded <- simpleEscape char -> (push decoded string{escape = NoEscape}, True)
    | char == 'u' -> (string{escape = InUnicodeEscape ""}, True)
    | otherwise -> (push "\\" string{escape = NoEscape}, False)
  InUnicodeEscape digits
    | isHexDigit char ->
        let digits' = digits <> T.singleton char
         in if T.length digits' < 4
              then (string{escape = InUnicodeEscape digits'}, True)
              else (appendUnit digits' string{escape = NoEscape}, True)
    | otherwise -> (push ("\\u" <> digits) string{escape = NoEscape}, False)
  NoEscape -> (string, False)

-- | 简单转义解码出的文本。
simpleEscape :: Char -> Maybe Text
simpleEscape char =
  lookup
    char
    [('"', "\""), ('\\', "\\"), ('/', "/"), ('b', "\b"), ('f', "\f"), ('n', "\n"), ('r', "\r"), ('t', "\t")]

-- | 记下字符串里新读到的文本。扣住的高代理项等不到低半边，换成替换字符。
appendString :: Text -> (OpenString, StreamingJsonParser) -> (OpenString, StreamingJsonParser)
appendString text (string, parser)
  | T.null text = (string, parser)
  | isJust string.pendingHigh = appendString text (push "\xfffd" string{pendingHigh = Nothing}, parser)
  | otherwise = (push text string, touch string parser)

{- | 记下 @\\u@ 转义解码出的一个码元（四位十六进制）。Text 存不下孤立的代理项：高代理项先扣住，后面紧
跟着低代理项时两个合成一个码点；等不到，或者本来就只是低代理项时，换成替换字符。
-}
appendUnit :: Text -> OpenString -> OpenString
appendUnit digits string
  | Just high <- string.pendingHigh
  , unit >= 0xdc00 =
      push (T.singleton (chr (0x10000 + (high - 0xd800) * 0x400 + (unit - 0xdc00)))) string{pendingHigh = Nothing}
  | isJust string.pendingHigh = appendUnit digits (push "\xfffd" string{pendingHigh = Nothing})
  | unit >= 0xd800 && unit <= 0xdbff = string{pendingHigh = Just unit}
  | unit >= 0xdc00 = push "\xfffd" string
  | otherwise = push (T.singleton (chr unit)) string
 where
  unit = T.foldl' (\value digit -> value * 16 + digitToInt digit) 0 digits

push :: Text -> OpenString -> OpenString
push text string = string{chunks = text : string.chunks}

-- | 值字符串的内容变了，快照过期。键字符串与非法位置上的值不进快照。
touch :: OpenString -> StreamingJsonParser -> StreamingJsonParser
touch string parser = case string.stringSlot of
  Just _ | ValueString <- string.stringTarget -> parser{dirty = True}
  _ -> parser

-- | 结束引号到了：键字符串成为对象最后读到的键，值字符串成为结束的值。
endString :: OpenString -> StreamingJsonParser -> StreamingJsonParser
endString string parser = case string.stringTarget of
  KeyString ->
    alterTop (alterBody (withKey (Key.fromText (stringText string)))) parser{openString = Nothing}
  ValueString ->
    valueEnded (place string.stringSlot (String (stringText string)) parser{openString = Nothing})

-- | 字符串到目前为止的文本；扣住的高代理项先按替换字符显示。
stringText :: OpenString -> Text
stringText string = case string.pendingHigh of
  Nothing -> T.concat (reverse string.chunks)
  Just _ -> T.concat (reverse ("\xfffd" : string.chunks))

-- | 结束的数字或字面量的值；其余（未知单词、不合法的数字）为 Nothing，被丢弃。
scalarValue :: Text -> Maybe JsonValue
scalarValue "true" = Just (Bool True)
scalarValue "false" = Just (Bool False)
scalarValue "null" = Just Null
scalarValue token = case numberShape token of
  WholeNumber -> numberValue token
  _ -> Nothing

-- | 未结束的数字或字面量显示的值：字面量的前缀、构成数字的已读数字，或者去掉没有数字的指数之后的部分。
pendingScalarValue :: Text -> Maybe JsonValue
pendingScalarValue token
  | token `T.isPrefixOf` "true" = Just (Bool True)
  | token `T.isPrefixOf` "false" = Just (Bool False)
  | token `T.isPrefixOf` "null" = Just Null
  | otherwise = case numberShape token of
      WholeNumber -> numberValue token
      NumberWithoutExponentDigits mantissa -> numberValue mantissa
      NotNumber -> Nothing

-- | 一段已读字符作为数字的样子。
data NumberShape
  = NotNumber
  | WholeNumber
  | -- | 完整的数字后面跟着没有数字的指数（如 @1.5e+@）；带上指数之前的数字
    NumberWithoutExponentDigits !Text

numberShape :: Text -> NumberShape
numberShape token
  | not (validInteger integerPart) || not validFraction = NotNumber
  | T.null afterFraction = WholeNumber
  | otherwise = case T.uncons afterFraction of
      Just (marker, afterMarker)
        | marker == 'e' || marker == 'E' ->
            let unsignedExponent = case T.uncons afterMarker of
                  Just (sign, rest) | sign == '+' || sign == '-' -> rest
                  _ -> afterMarker
                (digits, remainder) = T.span isDigit unsignedExponent
             in case (T.null digits, T.null remainder) of
                  (True, True) -> NumberWithoutExponentDigits (T.take (T.length token - T.length afterFraction) token)
                  (False, True) -> WholeNumber
                  _ -> NotNumber
      _ -> NotNumber
 where
  unsigned = case T.uncons token of
    Just ('-', rest) -> rest
    _ -> token
  (integerPart, afterInteger) = T.span isDigit unsigned
  (fraction, afterFraction) = case T.uncons afterInteger of
    Just ('.', afterDot) -> T.span isDigit afterDot
    _ -> (T.empty, afterInteger)

  -- 没有前导零：0 或者不以 0 开头的数字串。
  validInteger part = not (T.null part) && (part == "0" || T.head part /= '0')
  -- 小数点之后必须有数字：1. 不是数字。
  validFraction = not (T.isPrefixOf "." afterInteger) || not (T.null fraction)

-- | 数字的值，与 aeson 解析同一串数字得到的一致。指数超出 Scientific 能表示的范围时无法成值，被丢弃。
numberValue :: Text -> Maybe JsonValue
numberValue token = case eitherDecodeStrictText token of
  Right (Number number) -> Just (Number number)
  _ -> Nothing

-- | 值变了且付得起时换一份新的快照并扣掉额度；付不起时继续用上一份。
refreshSnapshot :: StreamingJsonParser -> StreamingJsonParser
refreshSnapshot parser
  | not parser.dirty = parser
  | cost > parser.credit = parser
  | otherwise = parser{credit = parser.credit - cost, dirty = False, snapshot = buildSnapshot parser}
 where
  cost = parser.pathCost + fromEnum (isJust (parser.openScalar >>= scalarSlot))

-- | 目前的值：没有开放容器时是根值，否则沿开放路径由内向外，把还开着的子值包进各层容器。
buildSnapshot :: StreamingJsonParser -> Maybe JsonValue
buildSnapshot parser = case parser.stack of
  [] -> maybe parser.rootValue (Just . snd) (liveValue parser)
  _ -> snd <$> wrapPath (reverse parser.stack) (liveValue parser)

-- | 最内层还开着的值：未结束的值字符串，或者显示得出来的未结束标量。没有时为 Nothing。
liveValue :: StreamingJsonParser -> Maybe (Slot, JsonValue)
liveValue parser
  | Just string <- parser.openString
  , ValueString <- string.stringTarget
  , Just slot <- string.stringSlot =
      Just (slot, String (stringText string))
  | Just scalar <- parser.openScalar
  , Just slot <- scalar.scalarSlot
  , scalar.scalarLength <= maxPendingScalarLength
  , Just value <- pendingScalarValue (scalarText scalar) =
      Just (slot, value)
  | otherwise = Nothing

{- | 由内向外逐层包裹：每层容器放进自己的开放子值，子值是下一层容器截至目前的值。
最外层容器的位置决定快照是否以它为根：处在无效位置的容器不进入快照。
-}
wrapPath :: [Frame] -> Maybe (Slot, JsonValue) -> Maybe (Slot, JsonValue)
wrapPath frames live = do
  (slot, value) <- wrap frames live
  rootSlot <- slot
  pure (rootSlot, value)
 where
  -- 容器连同它的开放子值。处在无效位置的容器位置为 Nothing，上一层不会放入它。
  wrap :: [Frame] -> Maybe (Slot, JsonValue) -> Maybe (Maybe Slot, JsonValue)
  wrap [] innerLive = (\(slot, value) -> (Just slot, value)) <$> innerLive
  wrap (frame : inner) innerLive =
    Just
      ( frame.frameSlot
      , frameWithChild frame (wrap inner innerLive >>= \(slot, value) -> (,value) <$> slot)
      )

frameWithChild :: Frame -> Maybe (Slot, JsonValue) -> JsonValue
frameWithChild frame child = case child of
  Just (slot, value) -> frameValue (setSlot slot value frame.frameBody)
  Nothing -> frameValue frame.frameBody
