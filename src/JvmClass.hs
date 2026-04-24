-- | JVM .class file serializer (JVM Spec §4, major=52 / Java 8).
--
-- base only — no bytestring, no containers.  Constant pool is an
-- association-list-like IORef-backed builder.
module JvmClass
  ( CpEntry(..)
  , CpBuilder
  , emptyCp
  , cpUtf8, cpInteger, cpString, cpClass, cpNameAndType
  , cpMethodref, cpFieldref
  , MethodEntry(..)
  , ClassFile(..)
  , StackMapFrame(..)
  , VerificationType(..)
  , serialize
  , writeClassFile
  , accPublic, accStatic, accSuper
  , u1, u2, u4
  ) where

import Data.Word (Word8)
import Data.IORef
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (ord)
import System.IO (openBinaryFile, IOMode(..), hClose, hSetBinaryMode)
import qualified System.IO as SIO

-- ---------------------------------------------------------------------------
-- Access flag constants
-- ---------------------------------------------------------------------------

accPublic, accStatic, accSuper :: Int
accPublic = 0x0001
accStatic = 0x0008
accSuper  = 0x0020

-- ---------------------------------------------------------------------------
-- Constant pool
-- ---------------------------------------------------------------------------

data CpEntry
  = CUtf8         !String
  | CInteger      !Int
  | CString       !Int             -- index of CUtf8
  | CClass        !Int             -- index of CUtf8 (internal name)
  | CNameAndType  !Int !Int
  | CFieldref     !Int !Int        -- class, nameAndType
  | CMethodref    !Int !Int
  deriving (Eq, Show)

-- Mutable, dedup'ing constant pool builder.
-- Entries are stored in 1-based JVM index order (reversed list under the
-- hood, since we prepend on add).
newtype CpBuilder = CpBuilder (IORef [CpEntry])

emptyCp :: IO CpBuilder
emptyCp = do
  r <- newIORef []
  return (CpBuilder r)

-- | Add an entry, deduping.  Returns the 1-based index.
addCp :: CpBuilder -> CpEntry -> IO Int
addCp (CpBuilder ref) entry = do
  es <- readIORef ref
  case findIndex1 entry es of
    Just i  -> return i
    Nothing -> do
      let es' = es ++ [entry]
      writeIORef ref es'
      return (length es')

-- 1-based linear search.
findIndex1 :: Eq a => a -> [a] -> Maybe Int
findIndex1 x = go 1
  where
    go _ [] = Nothing
    go i (y:ys) | x == y    = Just i
                | otherwise = go (i+1) ys

cpUtf8 :: CpBuilder -> String -> IO Int
cpUtf8 b s = addCp b (CUtf8 s)

cpInteger :: CpBuilder -> Int -> IO Int
cpInteger b n = addCp b (CInteger n)

cpString :: CpBuilder -> String -> IO Int
cpString b s = do
  u <- cpUtf8 b s
  addCp b (CString u)

-- | @cpClass b "Hello"@ or @cpClass b "java/lang/String"@.
cpClass :: CpBuilder -> String -> IO Int
cpClass b name = do
  u <- cpUtf8 b name
  addCp b (CClass u)

cpNameAndType :: CpBuilder -> String -> String -> IO Int
cpNameAndType b name desc = do
  nu <- cpUtf8 b name
  du <- cpUtf8 b desc
  addCp b (CNameAndType nu du)

cpMethodref :: CpBuilder -> String -> String -> String -> IO Int
cpMethodref b cls name desc = do
  ci <- cpClass b cls
  nt <- cpNameAndType b name desc
  addCp b (CMethodref ci nt)

cpFieldref :: CpBuilder -> String -> String -> String -> IO Int
cpFieldref b cls name desc = do
  ci <- cpClass b cls
  nt <- cpNameAndType b name desc
  addCp b (CFieldref ci nt)

-- ---------------------------------------------------------------------------
-- Class file representation
-- ---------------------------------------------------------------------------

data ClassFile = ClassFile
  { cfAccess     :: !Int
  , cfThisClass  :: !String
  , cfSuperClass :: !String
  , cfMethods    :: ![MethodEntry]
  , cfCp         :: !CpBuilder
  }

data MethodEntry = MethodEntry
  { meAccess     :: !Int
  , meName       :: !String
  , meDescriptor :: !String
  , meMaxStack   :: !Int
  , meMaxLocals  :: !Int
  , meCode       :: ![Word8]
  , meFrames     :: ![StackMapFrame]
  }

data StackMapFrame = StackMapFrame
  { smfOffset :: !Int                -- absolute code offset
  , smfLocals :: ![VerificationType]
  , smfStack  :: ![VerificationType]
  } deriving (Eq, Show)

data VerificationType
  = VTTop
  | VTInteger
  | VTObject !String                 -- internal name
  | VTNull
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- u1/u2/u4 big-endian emitters
-- ---------------------------------------------------------------------------

u1 :: Int -> [Word8]
u1 n = [fromIntegral (n .&. 0xff)]

u2 :: Int -> [Word8]
u2 n =
  [ fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral (n .&. 0xff)
  ]

u4 :: Int -> [Word8]
u4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xff)
  , fromIntegral ((n `shiftR` 16) .&. 0xff)
  , fromIntegral ((n `shiftR`  8) .&. 0xff)
  , fromIntegral ( n              .&. 0xff)
  ]

-- | Encode an ASCII string as "modified UTF-8" (for our subset this equals
-- plain UTF-8 since all source is ASCII).
utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap enc
  where
    enc c
      | co == 0              = [0xC0, 0x80]   -- null byte escape
      | co <= 0x7f           = [fromIntegral co]
      | co <= 0x7ff          =
          [ fromIntegral (0xC0 .|. (co `shiftR` 6))
          , fromIntegral (0x80 .|. (co .&. 0x3f))
          ]
      | otherwise            =
          [ fromIntegral (0xE0 .|. (co `shiftR` 12))
          , fromIntegral (0x80 .|. ((co `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 .|. (co .&. 0x3f))
          ]
      where co = ord c

-- ---------------------------------------------------------------------------
-- Serialize
-- ---------------------------------------------------------------------------

serialize :: ClassFile -> IO [Word8]
serialize cf = do
  -- Ensure this_class and super_class are in the pool.
  thisIdx  <- cpClass (cfCp cf) (cfThisClass cf)
  superIdx <- cpClass (cfCp cf) (cfSuperClass cf)
  -- Pre-register the "Code" and possibly "StackMapTable" UTF8s so method
  -- encoders can look them up without modifying the pool mid-serialization.
  _ <- cpUtf8 (cfCp cf) "Code"
  let needSmt = any (not . null . meFrames) (cfMethods cf)
  _ <- if needSmt then cpUtf8 (cfCp cf) "StackMapTable" else return 0
  -- Methods need their name_index, descriptor_index, and any CClass from
  -- VTObject frames.  Allocate those up front so the pool is final when we
  -- later encode frames.
  mapM_ (preallocMethod (cfCp cf)) (cfMethods cf)
  -- Now build the byte stream.
  methodsBytes <- concatMapM (encodeMethod (cfCp cf)) (cfMethods cf)
  poolEntries  <- readPool (cfCp cf)
  let poolBytes = concatMap encodeCpEntry poolEntries
      header =
           u4 0xCAFEBABE
        ++ u2 0                        -- minor
        ++ u2 52                       -- major (Java 8)
        ++ u2 (length poolEntries + 1)
        ++ poolBytes
        ++ u2 (cfAccess cf)
        ++ u2 thisIdx
        ++ u2 superIdx
        ++ u2 0                        -- interfaces
        ++ u2 0                        -- fields
        ++ u2 (length (cfMethods cf))
        ++ methodsBytes
        ++ u2 0                        -- class attributes
  return header

readPool :: CpBuilder -> IO [CpEntry]
readPool (CpBuilder r) = readIORef r

concatMapM :: Monad m => (a -> m [b]) -> [a] -> m [b]
concatMapM f xs = fmap concat (mapM f xs)

preallocMethod :: CpBuilder -> MethodEntry -> IO ()
preallocMethod cp me = do
  _ <- cpUtf8 cp (meName me)
  _ <- cpUtf8 cp (meDescriptor me)
  -- Any VTObject referenced from a frame becomes a CClass index.
  mapM_ (preallocFrame cp) (meFrames me)

preallocFrame :: CpBuilder -> StackMapFrame -> IO ()
preallocFrame cp (StackMapFrame _ locals stack) = do
  mapM_ (preallocVT cp) locals
  mapM_ (preallocVT cp) stack

preallocVT :: CpBuilder -> VerificationType -> IO ()
preallocVT cp (VTObject n) = do _ <- cpClass cp n; return ()
preallocVT _  _            = return ()

encodeCpEntry :: CpEntry -> [Word8]
encodeCpEntry e = case e of
  CUtf8 s ->
    let bs = utf8Bytes s
    in u1 1 ++ u2 (length bs) ++ bs
  CInteger n ->
    u1 3 ++ u4 n
  CClass ni ->
    u1 7 ++ u2 ni
  CString ui ->
    u1 8 ++ u2 ui
  CFieldref ci nt ->
    u1 9 ++ u2 ci ++ u2 nt
  CMethodref ci nt ->
    u1 10 ++ u2 ci ++ u2 nt
  CNameAndType ni di ->
    u1 12 ++ u2 ni ++ u2 di

encodeMethod :: CpBuilder -> MethodEntry -> IO [Word8]
encodeMethod cp me = do
  nameIdx <- cpUtf8 cp (meName me)
  descIdx <- cpUtf8 cp (meDescriptor me)
  codeNi  <- cpUtf8 cp "Code"
  let code     = meCode me
      codeLen  = length code
      hasSmt   = not (null (meFrames me))
      attrsCnt = if hasSmt then 1 else 0

  smtBytes <- if hasSmt
                then encodeStackMapTable cp (meFrames me)
                else return []

  let codeAttrBody =
           u2 (meMaxStack me)
        ++ u2 (meMaxLocals me)
        ++ u4 codeLen
        ++ code
        ++ u2 0                  -- exception table
        ++ u2 attrsCnt
        ++ smtBytes
      codeAttrLen = length codeAttrBody
      methodBody =
           u2 (meAccess me)
        ++ u2 nameIdx
        ++ u2 descIdx
        ++ u2 1                  -- one attribute: Code
        ++ u2 codeNi
        ++ u4 codeAttrLen
        ++ codeAttrBody
  return methodBody

encodeStackMapTable :: CpBuilder -> [StackMapFrame] -> IO [Word8]
encodeStackMapTable cp frames = do
  smtNi <- cpUtf8 cp "StackMapTable"
  let sorted = sortByOffset frames
  entryBytes <- encodeFrames cp sorted (-1)
  let body = u2 (length sorted) ++ entryBytes
  return (u2 smtNi ++ u4 (length body) ++ body)

encodeFrames :: CpBuilder -> [StackMapFrame] -> Int -> IO [Word8]
encodeFrames _  []     _      = return []
encodeFrames cp (f:fs) prev = do
  let delta = smfOffset f - prev - 1
  locBytes   <- concatMapM (encodeVT cp) (smfLocals f)
  stackBytes <- concatMapM (encodeVT cp) (smfStack f)
  let body =
           u1 255                         -- full_frame tag
        ++ u2 delta
        ++ u2 (length (smfLocals f))
        ++ locBytes
        ++ u2 (length (smfStack f))
        ++ stackBytes
  rest <- encodeFrames cp fs (smfOffset f)
  return (body ++ rest)

encodeVT :: CpBuilder -> VerificationType -> IO [Word8]
encodeVT cp vt = case vt of
  VTTop       -> return (u1 0)
  VTInteger   -> return (u1 1)
  VTNull      -> return (u1 5)
  VTObject n  -> do
    ci <- cpClass cp n
    return (u1 7 ++ u2 ci)

sortByOffset :: [StackMapFrame] -> [StackMapFrame]
sortByOffset = sortByKey smfOffset

sortByKey :: Ord b => (a -> b) -> [a] -> [a]
sortByKey _ []     = []
sortByKey f (x:xs) =
  let lt = [y | y <- xs, f y <  f x]
      ge = [y | y <- xs, f y >= f x]
  in sortByKey f lt ++ [x] ++ sortByKey f ge

-- ---------------------------------------------------------------------------
-- Write bytes to disk in binary mode.
-- ---------------------------------------------------------------------------

writeClassFile :: FilePath -> [Word8] -> IO ()
writeClassFile path bs = do
  h <- openBinaryFile path WriteMode
  hSetBinaryMode h True
  mapM_ (SIO.hPutChar h . toChar) bs
  hClose h
  where
    toChar :: Word8 -> Char
    toChar w = toEnum (fromIntegral w)
