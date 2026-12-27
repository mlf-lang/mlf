-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main where {
  import MLF.Primitive;
  import Bootstrap.Types;

  need b msg = if b then ioReturn () else panic msg;
  ok action = do { e <- action; need (eqString e "") e };
  bad action = do { e <- action; need (stringLength e > 0) "expected diagnostic" };
  get action = do {
    result <- action;
    case result of { (e, x) -> if eqString e "" then ioReturn x else panic e }
  };
  rejected action = do {
    result <- action;
    case result of { (e, x) -> do {
      need (stringLength e > 0) "expected rejected action"; ioReturn x
    } }
  };
  noHandle action = do { x <- rejected action; need (x == 0) "nonzero failed handle" };
  noBytes action = do {
    a <- rejected action; n <- lengthByteArray a; need (n == 0) "partial read"
  };
  noReader action = do {
    r <- rejected action;
    case r of { (h, n) -> need (h == 0 && n == 0) "nonzero failed reader" }
  };
  churn n = if n == 0 then ioReturn () else do {
    a <- newByteArray (if n > 30000 then 8192 else 256) 88;
    writeByteArray a 255 77; churn (n - 1)
  };
  checkCopy a = do {
    let { op = copyByteArraySliceOrError (a, 1) (a, 0) 3 };
    seq op (ioReturn ());
    writeByteArray a 0 65; ok op;
    x <- byteArrayFromString "AAbc";
    same <- byteArrayEqual a x; need same "backward overlap";
    ok (copyByteArraySliceOrError (a, 0) (a, 1) 3);
    y <- byteArrayFromString "Abcc";
    ok (copyByteArraySliceOrError (a, 4) (y, 4) 0);
    bad (copyByteArraySliceOrError (a, 0) (x, 2) 3);
    bad (copyByteArraySliceOrError (a, 2) (x, 0) 3);
    bad (copyByteArraySliceOrError (a, 0) (x, 0) (-1));
    bad (copyByteArraySliceOrError (a, (-1)) (x, 0) 1);
    bad (copyByteArraySliceOrError (a, 0) (x, 9223372036854775807) 2);
    bad (copyByteArraySliceOrError (a, 0) (x, 1) 9223372036854775807);
    unchanged <- byteArrayEqual a y; need unchanged "copy rollback"
  };
  sticky writer sha a = do {
    b <- get (newByteBufOrError 1 2);
    byteBufPutU8 b 42; byteBufPutVarInt b 128;
    byteBufPutU8 b 256; byteBufPutUtf8 b "x"; byteBufPutSlice b a (0, 1);
    let { msg = "byte buffer limit exceeded" };
    pair <- byteBufLengthOrError b;
    case pair of { (e, n) -> need (eqString e msg && n == 0) "first error lost" };
    w <- writeByteBufOrError writer b; need (eqString w msg) "write ignored error";
    h <- sha256FeedByteBufOrError sha b; need (eqString h msg) "hash ignored error";
    result <- byteBufFinishOrError b;
    case result of { (e, bytes) -> do {
      len <- lengthByteArray bytes; need (eqString e msg && len == 0) "failed finish"
    } };
    stale <- byteBufLengthOrError b;
    case stale of { (e, n) -> need (eqString e "invalid byte buffer" && n == 0) "live after finish" };
    byteBufAbort b; byteBufPutU8 b 1; byteBufPutU8 sha 256; byteBufPutU8 0 42;
    c <- get (newByteBufOrError 0 8);
    byteBufPutU8 c (-1); noHandle (byteBufLengthOrError c); byteBufAbort c;
    d <- get (newByteBufOrError 0 8);
    byteBufPutVarInt d (-1); noBytes (byteBufFinishOrError d);
    f <- get (newByteBufOrError 0 8);
    byteBufPutSlice f a (3, 2); noBytes (byteBufFinishOrError f);
    g <- get (newByteBufOrError 0 8);
    byteBufPutSlice g a ((-1), 1); noBytes (byteBufFinishOrError g);
    k <- get (newByteBufOrError 0 2);
    byteBufPutUtf8 k "雪"; noBytes (byteBufFinishOrError k)
  };
  fill buf a = do {
    byteBufPutU8 buf 255;
    byteBufPutVarInt buf 0; byteBufPutVarInt buf 127;
    byteBufPutVarInt buf 128; byteBufPutVarInt buf 16383;
    byteBufPutVarInt buf 16384; byteBufPutVarInt buf 9223372036854775807;
    byteBufPutUtf8 buf ("A" ++ stringFromCode 0 ++ "é雪");
    n <- get (byteBufLengthOrError buf); need (n == 26) "buffer prefix";
    byteBufPutSlice buf a (1, 2); byteBufPutSlice buf a (4, 0)
  };
  checkReader path a = do {
    noReader (openByteReaderOrError path 29);
    noReader (openByteReaderOrError path (-1));
    noReader (openByteReaderOrError (path ++ stringFromCode 0) 30);
    r <- get (openByteReaderOrError path 30);
    case r of { (h, n) -> do {
      need (h > 0 && n == 30) "open size";
      bad (writeByteBufOrError h h);
      noBytes (readByteRangeOrError h (-1) 1);
      noBytes (readByteRangeOrError h 0 (-1));
      noBytes (readByteRangeOrError h 30 1);
      noBytes (readByteRangeOrError h 31 0);
      noBytes (readByteRangeOrError h 9223372036854775807 2);
      z <- get (readByteRangeOrError h 30 0);
      nz <- lengthByteArray z; need (nz == 0) "empty range";
      suffix <- get (readByteRangeOrError h 28 2);
      ref <- byteArrayFromString "bc";
      t <- byteArrayEqual suffix ref; need t "writer slice";
      prefix <- get (readByteRangeOrError h 0 28);
      u <- byteArrayEqual prefix a; need u "writer buffer";
      ok (writeByteFileOrError path ref);
      noBytes (readByteRangeOrError h 0 n);
      ok (closeByteHandleOrError h); bad (closeByteHandleOrError h);
      noBytes (readByteRangeOrError h 0 0)
    } }
  };
  checkReuse = do {
    buf <- get (newByteBufOrError 0 2);
    let { put = byteBufPutU8 buf; twice = put 65 };
    seq put (seq twice (ioReturn ()));
    before <- get (byteBufLengthOrError buf); need (before == 0) "early append";
    twice; twice;
    bytes <- get (byteBufFinishOrError buf);
    expected <- byteArrayFromString "AA";
    same <- byteArrayEqual bytes expected; need same "reused append action"
  };
  checks path count = do {
    checkReuse;
    seq (readByteRangeOrError (panic "early") (panic "off") (panic "len")) (ioReturn ());
    seq (copyByteArraySliceOrError (panic "dst") (panic "src") (panic "n")) (ioReturn ());
    seq (newByteBufOrError (panic "init") (panic "bound")) (ioReturn ());
    noHandle (newByteBufOrError (-1) 0); noHandle (newByteBufOrError 2 1);
    noHandle (newByteBufOrError 0 1152921504606846976);
    z <- get (newByteBufOrError 0 0);
    byteBufPutUtf8 z ""; byteBufPutU8 z 0; noHandle (byteBufLengthOrError z);
    byteBufAbort z; byteBufAbort z; byteBufAbort 0; sha256Abort 0;
    noHandle (byteBufLengthOrError z); noHandle (byteBufLengthOrError 0);
    noHandle (openByteWriterOrError (path ++ stringFromCode 0));
    writer <- get (openByteWriterOrError path);
    noHandle (openByteWriterOrError path);
    bad (closeByteHandleOrError 0); noBytes (readByteRangeOrError writer 0 0);
    let { start = sha256StartOrError };
    s <- get start; t <- get start;
    need (s > 0 && t > 0 && s /= t) "sha256Start reused";
    buf <- get (newByteBufOrError 0 28);
    bad (closeByteHandleOrError s); bad (closeByteHandleOrError buf);
    sha256Abort buf; byteBufAbort s; sha256Abort writer;
    noHandle (byteBufLengthOrError s);
    byteBufPutU8 z 1; bad (sha256FeedByteBufOrError buf s);
    a <- byteArrayFromString "abcd";
    checkCopy a; sticky writer s a;
    let { feed = sha256FeedOrError t; fromA = feed a; deferred = fromA (0, 1) };
    seq feed (seq fromA (ioReturn ()));
    seq deferred (ioReturn ());
    fill buf a;
    ok (sha256FeedByteBufOrError s buf);
    bad (sha256FeedOrError s a (2, 3));
    churn count;
    ok deferred;
    ok (writeByteBufOrError writer buf);
    bad (writeByteSliceOrError writer a (3, 2));
    ok (writeByteSliceOrError writer a (1, 2));
    ok (closeByteHandleOrError writer);
    bad (writeByteSliceOrError writer a (0, 0));
    n <- get (byteBufLengthOrError buf); need (n == 28) "consumed buffer";
    bytes <- get (byteBufFinishOrError buf);
    noBytes (byteBufFinishOrError buf); byteBufAbort buf;
    digest <- get (sha256FinishOrError s); expected <- byteArrayDigest bytes;
    need (eqString digest expected && eqString digest "5125bd4d87b3e3a8b9da705563410547724fc50848818ddde3ed2c0fb269fb6b") "wire bytes";
    ok (fromA (1, 3)); ok (fromA (4, 0));
    second <- get (sha256FinishOrError t); ref <- byteArrayDigest a;
    need (eqString second ref) "interleaved hash";
    again <- rejected (sha256FinishOrError t); need (eqString again "") "failed finish";
    sha256Abort s; sha256Abort t; bad (sha256FeedOrError t a (0, 0));
    empty <- get start; d <- get (sha256FinishOrError empty);
    need (eqString d "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855") "empty SHA";
    unused <- get start; sha256Abort unused; sha256Abort unused;
    bad (sha256FeedOrError unused a (0, 0));
    checkReader path bytes; putStrLn digest
  };
  main = do {
    path <- getArg 0; count <- getArg 1;
    if eqString path "order"
      then do { _ <- copyByteArraySliceOrError (panic "first", panic "second") (panic "third") (panic "fourth"); ioReturn () }
      else if eqString path "put-order"
        then byteBufPutU8 (panic "left-put") (panic "right-put")
        else if eqString path "put-right"
          then byteBufPutU8 0 (panic "right-put")
          else checks path (readInt count)
  }
}
