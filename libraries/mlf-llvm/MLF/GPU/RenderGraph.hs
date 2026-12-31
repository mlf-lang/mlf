-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.GPU.RenderGraph where

import Bootstrap.NCG.Metal
  ( MetalArtifact,
    metalSource,
  )
import Bootstrap.Native.ShaderDSL
  ( CompiledShader,
    ModuleM,
    compileShader,
    compiledSource,
  )
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Device initialization flags for gpuDeviceNewOrError.
gpuFlagNone :: Int
gpuFlagNone = 0

gpuFlagOidn :: Int
gpuFlagOidn = 1

gpuFlagRaytracing :: Int
gpuFlagRaytracing = 2

gpuFlagRaytracingAndOidn :: Int
gpuFlagRaytracingAndOidn = 3

-- Buffer operation modes packed into ((mode & 0xFF) << 16) | (slot & 0xFFFF).
gpuBufModeUploadShared :: Int
gpuBufModeUploadShared = 0

gpuBufModeAllocShared :: Int
gpuBufModeAllocShared = 1

gpuBufModeAllocPrivate :: Int
gpuBufModeAllocPrivate = 2

gpuBufModeReadback :: Int
gpuBufModeReadback = 3

-- Texture & image pixel formats shared across gpuTextureOrError / decodeImageRgbaOrError.
gpuFmtRgba8Unorm :: Int
gpuFmtRgba8Unorm = 0

gpuFmtRgba16Float :: Int
gpuFmtRgba16Float = 1

gpuFmtRgba32Float :: Int
gpuFmtRgba32Float = 2

-- PNG source buffer formats for GraphWritePng.
gpuPngRgb24 :: Int
gpuPngRgb24 = 0

gpuPngRgba8 :: Int
gpuPngRgba8 = 1

gpuPngRgba32F :: Int
gpuPngRgba32F = 2

-- Persistent file streaming modes for GraphStreamFile.
gpuStreamOverwrite :: Int
gpuStreamOverwrite = 0

gpuStreamAppend :: Int
gpuStreamAppend = 1

gpuStreamClose :: Int
gpuStreamClose = 2

gpuStreamResetAndWrite :: Int
gpuStreamResetAndWrite = 3

-- Typed GPU handles managed by the generation-checked C11/Metal runtime.
data GpuDevice = GpuDevice !Int

gpuDeviceHandle :: GpuDevice -> Int
gpuDeviceHandle (GpuDevice h) = h

data GpuBuf = GpuBuf !Int !Int

gpuBufSlot :: GpuBuf -> Int
gpuBufSlot (GpuBuf s _) = s

gpuBufBytes :: GpuBuf -> Int
gpuBufBytes (GpuBuf _ n) = n

data GpuTex = GpuTex !Int !Int !Int !Int

gpuTexSlot :: GpuTex -> Int
gpuTexSlot (GpuTex s _ _ _) = s

data GpuBlas = GpuBlas !Int

gpuBlasSlot :: GpuBlas -> Int
gpuBlasSlot (GpuBlas s) = s

data GpuPso = GpuPso !Int String

gpuPsoSlot :: GpuPso -> Int
gpuPsoSlot (GpuPso s _) = s

gpuPsoEntry :: GpuPso -> String
gpuPsoEntry (GpuPso _ e) = e

-- Compute pass resource bindings & strip-tiling watchdog configuration.
data ComputeBufBind
  = BindGpuBuf !Int GpuBuf !Int
  | BindGpuBlas !Int GpuBlas

data ComputeInlineBind
  = BindInlineU32s !Int [Int]
  | BindInlineI32s !Int [Int]
  | BindInlineF32s !Int [Double]
  | BindInlineBytes !Int ByteArray !Int !Int

data ComputeTexBind
  = BindGpuTex !Int GpuTex

data StripTileConfig
  = NoStripTile
  | StripTile !Int !Int !Int

-- Declarative GPU RenderGraph command vocabulary executed in a single submission.
data GraphCmd
  = GraphBuildStaticBlas GpuBlas GpuBuf !Int !Int !Int
  | GraphBuildMotionBlas GpuBlas GpuBuf GpuBuf !Int !Int !Int
  | GraphCompute
      GpuPso
      (Int, Int, Int)
      (Int, Int, Int)
      StripTileConfig
      [ComputeBufBind]
      [ComputeInlineBind]
      [ComputeTexBind]
  | GraphOidnDenoise !Int !Int GpuBuf GpuBuf GpuBuf GpuBuf
  | GraphWritePng GpuBuf !Int !Int !Int !Int String
  | GraphStreamFile GpuBuf !Int !Int !Int String

-- RenderGraph monad accumulating GPU commands in submission order.
data GraphM a = GraphM ([GraphCmd] -> (a, [GraphCmd]))

runGraphM :: forall a. GraphM a -> (a, [GraphCmd])
runGraphM (GraphM f) =
  case f [] of
    (x, rev) -> (x, L.reverse rev)

instance Functor GraphM where
  fmap f (GraphM g) =
    GraphM
      ( \acc ->
          case g acc of
            (x, acc1) -> (f x, acc1)
      )

instance Applicative GraphM where
  pure x = GraphM (\acc -> (x, acc))
  (<*>) (GraphM gf) (GraphM gx) =
    GraphM
      ( \acc0 ->
          case gf acc0 of
            (f, acc1) ->
              case gx acc1 of
                (x, acc2) -> (f x, acc2)
      )

instance Monad GraphM where
  (>>=) (GraphM gx) k =
    GraphM
      ( \acc0 ->
          case gx acc0 of
            (x, acc1) ->
              case k x of
                GraphM gy -> gy acc1
      )

emitCmd :: GraphCmd -> GraphM ()
emitCmd cmd = GraphM (\acc -> ((), cmd : acc))

cmdBuildStaticBlas :: GpuBlas -> GpuBuf -> Int -> Int -> Int -> GraphM ()
cmdBuildStaticBlas blas vbuf byteOff stride triCount =
  emitCmd (GraphBuildStaticBlas blas vbuf byteOff stride triCount)

cmdBuildMotionBlas :: GpuBlas -> GpuBuf -> GpuBuf -> Int -> Int -> Int -> GraphM ()
cmdBuildMotionBlas blas vbuf0 vbuf1 byteOff stride triCount =
  emitCmd (GraphBuildMotionBlas blas vbuf0 vbuf1 byteOff stride triCount)

cmdCompute2D ::
  GpuPso ->
  (Int, Int) ->
  (Int, Int) ->
  [ComputeBufBind] ->
  [ComputeInlineBind] ->
  [ComputeTexBind] ->
  GraphM ()
cmdCompute2D pso (gw, gh) (tw, th) bufs inlines texs =
  emitCmd (GraphCompute pso (gw, gh, 1) (tw, th, 1) NoStripTile bufs inlines texs)

cmdComputeTiled2D ::
  GpuPso ->
  (Int, Int) ->
  (Int, Int) ->
  StripTileConfig ->
  [ComputeBufBind] ->
  [ComputeInlineBind] ->
  [ComputeTexBind] ->
  GraphM ()
cmdComputeTiled2D pso (gw, gh) (tw, th) tileCfg bufs inlines texs =
  emitCmd (GraphCompute pso (gw, gh, 1) (tw, th, 1) tileCfg bufs inlines texs)

cmdCompute1D ::
  GpuPso ->
  Int ->
  Int ->
  [ComputeBufBind] ->
  [ComputeInlineBind] ->
  GraphM ()
cmdCompute1D pso totalThreads tgSize bufs inlines =
  emitCmd (GraphCompute pso (totalThreads, 1, 1) (tgSize, 1, 1) NoStripTile bufs inlines [])

cmdOidnDenoise :: Int -> Int -> GpuBuf -> GpuBuf -> GpuBuf -> GpuBuf -> GraphM ()
cmdOidnDenoise w h colorBuf albedoBuf normalBuf outBuf =
  emitCmd (GraphOidnDenoise w h colorBuf albedoBuf normalBuf outBuf)

cmdWritePng :: GpuBuf -> Int -> Int -> Int -> Int -> String -> GraphM ()
cmdWritePng srcBuf byteOff w h fmt path =
  emitCmd (GraphWritePng srcBuf byteOff w h fmt path)

cmdStreamFile :: GpuBuf -> Int -> Int -> Int -> String -> GraphM ()
cmdStreamFile srcBuf byteOff byteLen mode path =
  emitCmd (GraphStreamFile srcBuf byteOff byteLen mode path)

-- IEEE-754 binary64 -> binary32 bit encoder for inline F32 shader uniforms.
doubleToF32Bits :: Double -> Int
doubleToF32Bits d =
  let b64 = doubleToBits d
      sign32 = shiftLInt (andInt (unsignedShiftRInt b64 63) 1) 31
      exp64 = andInt (unsignedShiftRInt b64 52) 2047
      mant64 = andInt b64 4503599627370495
   in if exp64 == 2047
        then
          let m32 = if mant64 == 0 then 0 else 4194304
           in orInt sign32 (orInt (shiftLInt 255 23) m32)
        else
          if exp64 == 0
            then sign32
            else
              let e32 = exp64 - 1023 + 127
               in if e32 >= 255
                    then orInt sign32 (shiftLInt 255 23)
                    else
                      if e32 <= 0
                        then sign32
                        else
                          let roundBit = andInt (unsignedShiftRInt mant64 28) 1
                              m23 = andInt (unsignedShiftRInt mant64 29) 8388607
                              mRounded = m23 + roundBit
                           in if mRounded >= 8388608
                                then
                                  let eNext = e32 + 1
                                   in if eNext >= 255
                                        then orInt sign32 (shiftLInt 255 23)
                                        else orInt sign32 (shiftLInt eNext 23)
                                else orInt sign32 (orInt (shiftLInt e32 23) mRounded)

putU32LE :: Int -> Int -> IO ()
putU32LE h v = do
  byteBufPutU8 h (andInt v 255)
  byteBufPutU8 h (andInt (unsignedShiftRInt v 8) 255)
  byteBufPutU8 h (andInt (unsignedShiftRInt v 16) 255)
  byteBufPutU8 h (andInt (unsignedShiftRInt v 24) 255)

putZeroPad4 :: Int -> Int -> IO ()
putZeroPad4 h byteLen =
  let rem4 = andInt byteLen 3
   in if rem4 == 0
        then ioReturn ()
        else
          let padCount = 4 - rem4
              loop i =
                if i <= 0
                  then ioReturn ()
                  else do
                    byteBufPutU8 h 0
                    loop (i - 1)
           in loop padCount

putPaddedUtf8 :: Int -> String -> IO ()
putPaddedUtf8 h s = do
  let ulen = stringUtf8Length s
  putU32LE h ulen
  byteBufPutUtf8 h s
  putZeroPad4 h ulen

putListIO :: forall a. (a -> IO ()) -> [a] -> IO ()
putListIO f xs = case xs of
  [] -> ioReturn ()
  x : rest -> do
    f x
    putListIO f rest

encodeInlineBind :: Int -> ComputeInlineBind -> IO ()
encodeInlineBind h b = case b of
  BindInlineU32s idx vals -> do
    putU32LE h idx
    putU32LE h (L.length vals * 4)
    putListIO (putU32LE h) vals
  BindInlineI32s idx vals -> do
    putU32LE h idx
    putU32LE h (L.length vals * 4)
    putListIO (putU32LE h) vals
  BindInlineF32s idx vals -> do
    putU32LE h idx
    putU32LE h (L.length vals * 4)
    putListIO (\d -> putU32LE h (doubleToF32Bits d)) vals
  BindInlineBytes idx arr off len -> do
    putU32LE h idx
    putU32LE h len
    byteBufPutSlice h arr (off, len)
    putZeroPad4 h len

encodeBufBind :: Int -> ComputeBufBind -> IO ()
encodeBufBind h b = case b of
  BindGpuBuf idx (GpuBuf slot _) byteOff -> do
    putU32LE h idx
    putU32LE h (andInt slot 65535)
    putU32LE h byteOff
  BindGpuBlas idx (GpuBlas bslot) -> do
    putU32LE h idx
    putU32LE h (orInt 2147483648 (andInt bslot 65535))
    putU32LE h 0

encodeTexBind :: Int -> ComputeTexBind -> IO ()
encodeTexBind h (BindGpuTex idx (GpuTex slot _ _ _)) = do
  putU32LE h idx
  putU32LE h slot

encodeGraphCmd :: Int -> GraphCmd -> IO ()
encodeGraphCmd h cmd = case cmd of
  GraphBuildStaticBlas (GpuBlas bSlot) (GpuBuf pSlot _) pOff stride tris -> do
    putU32LE h 1
    putU32LE h bSlot
    putU32LE h pSlot
    putU32LE h pOff
    putU32LE h stride
    putU32LE h tris
  GraphBuildMotionBlas (GpuBlas bSlot) (GpuBuf p0Slot _) (GpuBuf p1Slot _) pOff stride tris -> do
    putU32LE h 2
    putU32LE h bSlot
    putU32LE h p0Slot
    putU32LE h p1Slot
    putU32LE h pOff
    putU32LE h stride
    putU32LE h tris
  GraphCompute (GpuPso psoSlot _) (gx, gy, gz) (tx, ty, tz) tileCfg bufs inlines texs -> do
    let (tMax, tIdx, tExtra) = case tileCfg of
          NoStripTile -> (0, 0, 0)
          StripTile m ix ex -> (m, ix, ex)
    putU32LE h 3
    putU32LE h psoSlot
    putU32LE h gx
    putU32LE h gy
    putU32LE h gz
    putU32LE h tx
    putU32LE h ty
    putU32LE h tz
    putU32LE h tMax
    putU32LE h tIdx
    putU32LE h tExtra
    putU32LE h (L.length bufs)
    putListIO (encodeBufBind h) bufs
    putU32LE h (L.length inlines)
    putListIO (encodeInlineBind h) inlines
    putU32LE h (L.length texs)
    putListIO (encodeTexBind h) texs
  GraphOidnDenoise w ht (GpuBuf cS _) (GpuBuf aS _) (GpuBuf nS _) (GpuBuf oS _) -> do
    putU32LE h 4
    putU32LE h w
    putU32LE h ht
    putU32LE h cS
    putU32LE h aS
    putU32LE h nS
    putU32LE h oS
  GraphWritePng (GpuBuf bS _) bOff w ht fmt path -> do
    putU32LE h 5
    putU32LE h bS
    putU32LE h bOff
    putU32LE h w
    putU32LE h ht
    putU32LE h fmt
    putPaddedUtf8 h path
  GraphStreamFile (GpuBuf bS _) bOff bLen mode path -> do
    putU32LE h 6
    putU32LE h bS
    putU32LE h bOff
    putU32LE h bLen
    putU32LE h mode
    putPaddedUtf8 h path

encodeRenderGraph :: [GraphCmd] -> IO (Either String ByteArray)
encodeRenderGraph cmds = do
  (errNew, h) <- newByteBufOrError 1024 16777216
  if L.not (eqString errNew "")
    then ioReturn (Left errNew)
    else do
      -- Magic 'MFGP' = 0x5047464D
      putU32LE h 1346848333
      putU32LE h (L.length cmds)
      putListIO (encodeGraphCmd h) cmds
      (errFin, arr) <- byteBufFinishOrError h
      if eqString errFin ""
        then ioReturn (Right arr)
        else ioReturn (Left errFin)

-- High-level checked IO wrappers over primitives 163..169.
openGpuDevice :: Int -> IO (Either String GpuDevice)
openGpuDevice flags = do
  (err, h) <- gpuDeviceNewOrError flags
  if eqString err ""
    then ioReturn (Right (GpuDevice h))
    else ioReturn (Left err)

closeGpuDevice :: GpuDevice -> IO String
closeGpuDevice (GpuDevice h) = gpuReleaseOrError h 0

packSlotMode :: Int -> Int -> Int
packSlotMode slot mode =
  orInt (shiftLInt (andInt mode 255) 16) (andInt slot 65535)

dummyEmptyBytes :: IO ByteArray
dummyEmptyBytes = newByteArray 1 0

allocGpuBufShared :: GpuDevice -> Int -> Int -> IO (Either String GpuBuf)
allocGpuBufShared (GpuDevice dev) requestedSlot byteLen = do
  dummy <- dummyEmptyBytes
  (err, slot) <- gpuBufferOrError (dev, packSlotMode requestedSlot gpuBufModeAllocShared) (dummy, 0) byteLen
  if eqString err ""
    then ioReturn (Right (GpuBuf slot byteLen))
    else ioReturn (Left err)

allocGpuBufPrivate :: GpuDevice -> Int -> Int -> IO (Either String GpuBuf)
allocGpuBufPrivate (GpuDevice dev) requestedSlot byteLen = do
  dummy <- dummyEmptyBytes
  (err, slot) <- gpuBufferOrError (dev, packSlotMode requestedSlot gpuBufModeAllocPrivate) (dummy, 0) byteLen
  if eqString err ""
    then ioReturn (Right (GpuBuf slot byteLen))
    else ioReturn (Left err)

uploadGpuBuf :: GpuDevice -> Int -> ByteArray -> Int -> Int -> IO (Either String GpuBuf)
uploadGpuBuf (GpuDevice dev) requestedSlot bytes offset byteLen = do
  (err, slot) <- gpuBufferOrError (dev, packSlotMode requestedSlot gpuBufModeUploadShared) (bytes, offset) byteLen
  if eqString err ""
    then ioReturn (Right (GpuBuf slot byteLen))
    else ioReturn (Left err)

readbackGpuBuf :: GpuDevice -> GpuBuf -> ByteArray -> Int -> Int -> IO String
readbackGpuBuf (GpuDevice dev) (GpuBuf slot _) dst offset byteLen = do
  (err, _) <- gpuBufferOrError (dev, packSlotMode slot gpuBufModeReadback) (dst, offset) byteLen
  ioReturn err

uploadGpuTex2D :: GpuDevice -> Int -> Int -> Int -> Int -> ByteArray -> Int -> IO (Either String GpuTex)
uploadGpuTex2D (GpuDevice dev) requestedSlot w h fmt bytes offset = do
  (err, slot) <- gpuTextureOrError (dev, requestedSlot) ((w, h), (1, fmt)) (bytes, offset)
  if eqString err ""
    then ioReturn (Right (GpuTex slot w h 1))
    else ioReturn (Left err)

uploadGpuTex3D :: GpuDevice -> Int -> Int -> Int -> Int -> Int -> ByteArray -> Int -> IO (Either String GpuTex)
uploadGpuTex3D (GpuDevice dev) requestedSlot w h d fmt bytes offset = do
  (err, slot) <- gpuTextureOrError (dev, requestedSlot) ((w, h), (d, fmt)) (bytes, offset)
  if eqString err ""
    then ioReturn (Right (GpuTex slot w h d))
    else ioReturn (Left err)

compileGpuPipelineMsl :: GpuDevice -> String -> String -> IO (Either String GpuPso)
compileGpuPipelineMsl (GpuDevice dev) mslSrc entryName = do
  (err, slot) <- gpuPipelineOrError dev mslSrc entryName
  if eqString err ""
    then ioReturn (Right (GpuPso slot entryName))
    else ioReturn (Left err)

compileGpuArtifact :: GpuDevice -> MetalArtifact -> String -> IO (Either String GpuPso)
compileGpuArtifact dev art entryName =
  compileGpuPipelineMsl dev (metalSource art) entryName

compileGpuShader :: GpuDevice -> ModuleM () -> String -> IO (Either String (CompiledShader, GpuPso))
compileGpuShader dev modBuilder entryName =
  case compileShader modBuilder of
    Left err -> ioReturn (Left err)
    Right cs -> do
      res <- compileGpuPipelineMsl dev (compiledSource cs) entryName
      case res of
        Left err -> ioReturn (Left err)
        Right pso -> ioReturn (Right (cs, pso))

submitRenderGraph :: GpuDevice -> GraphM () -> IO (Either String Double)
submitRenderGraph (GpuDevice dev) graphBuilder = do
  let ((), cmds) = runGraphM graphBuilder
  enc <- encodeRenderGraph cmds
  case enc of
    Left err -> ioReturn (Left err)
    Right cmdBytes -> do
      cmdLen <- lengthByteArray cmdBytes
      (errSub, gpuMs) <- gpuSubmitGraphOrError dev cmdBytes cmdLen
      if eqString errSub ""
        then ioReturn (Right gpuMs)
        else ioReturn (Left errSub)

decodeImageBytes :: ByteArray -> Int -> Int -> Int -> IO (Either String ((Int, Int), ByteArray))
decodeImageBytes bytes offset byteLen targetFmt = do
  (err, payload) <- decodeImageRgbaOrError (bytes, (offset, byteLen)) targetFmt
  if eqString err ""
    then ioReturn (Right payload)
    else ioReturn (Left err)
