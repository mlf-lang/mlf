-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Native where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.RuntimeIR as IR;
  import Bootstrap.LLVM.Build;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.Kernel as K;
  import qualified Bootstrap.LLVM.Optimize as O;
  data TableUpdate = TableUpdate XName IR.CoreExpr IR.CoreExpr IR.CoreExpr XName IR.CoreExpr;
  boxed :: Scalar -> Build String;
  boxed value =
    case value of {
      Boxed v -> cgPure v;
      Floating v -> call "@mlf_double" (args1 ("double " ++ v))
    };
  floating :: Scalar -> Build String;
  floating value =
    case value of {
      Floating v -> cgPure v;
      Boxed v ->
        do {
          old <- gets (\state -> M.lookup compareString v (unboxedDoubles state));
          case old of {
            Just x -> cgPure x;
            Nothing ->
              do {
                x <- loadWhnfAt "double" v 8;
                modify
                  (\state ->
                     withUnboxedDoubles (M.insert compareString v x (unboxedDoubles state)) state);
                cgPure x
              }
          }
        }
    };
  scalarArgument :: Scalar -> String;
  scalarArgument value =
    case value of {
      Floating v -> ("double " ++ v);
      Boxed v -> pointer v
    };
  isFloating :: Scalar -> Bool;
  isFloating value =
    case value of {
      Floating v -> True;
      Boxed v -> False
    };
  invokeKernel :: XName -> A.WorkerFunction -> [] Scalar -> Build String;
  invokeKernel name f arguments =
    do {
      invocation <- kernelCall name f arguments;
      case invocation of {
        (,) code values -> call code (L.map scalarArgument values)
      }
    };
  promoteDouble :: Map String String -> Scalar -> Scalar;
  promoteDouble doubles value =
    case value of {
      Floating x -> value;
      Boxed x ->
        case M.lookup compareString x doubles of {
          Just number -> Floating number;
          Nothing -> value
        }
    };
  boundedScalar :: Map String ((,) Int Int) -> Int -> Scalar -> Bool;
  boundedScalar facts limit value =
    case value of {
      Floating x -> False;
      Boxed x ->
        case M.lookup compareString x facts of {
          Nothing -> False;
          Just ((,) lo hi) -> ((lo >= 0) && (hi < limit))
        }
    };
  requestedMode :: Map String ((,) Int Int) ->
                   Set XName -> Set XName -> Bool -> XName -> Scalar -> NativeMode;
  requestedMode facts counters indices narrow name value =
    case value of {
      Floating v -> UnboxedDouble;
      Boxed v ->
        if (narrow && S.member O.compareName name indices)
        then SmallIndex
        else if (S.member O.compareName name counters &&
                 boundedScalar facts 4611686018427387904 value)
             then NonnegativeInt
             else General
    };
  specialized :: [] NativeMode -> Bool;
  specialized modes = L.any (\mode -> (modeCode mode /= 0)) modes;
  variantCount :: XName -> Set ((,) XName ([] NativeMode)) -> Int;
  variantCount name variants =
    L.length
      (L.filter
         (\entry ->
            case entry of {
              (,) n modes -> (O.eqName n name && specialized modes)
            })
         (S.toList variants));
  kernelCall :: XName -> A.WorkerFunction -> [] Scalar -> Build ((,) String ([] Scalar));
  kernelCall name f arguments =
    do {
      facts <- gets scalarRanges;
      doubles <- gets unboxedDoubles;
      let {
        values = L.map (promoteDouble doubles) arguments
      };
      let {
        counters = zeroTested (A.functionBody f)
      };
      let {
        indices = integerParameters (A.functionBody f)
      };
      collects <- gets (\state -> S.member O.compareName name (collectingKernels state));
      let {
        narrow =
          (L.not collects &&
           (indexLoop (A.functionBody f) &&
            L.all
              (\entry ->
                 case entry of {
                   (,) n v ->
                     if S.member O.compareName n indices
                     then boundedScalar facts 2147483648 v
                     else True
                 })
              (L.zip (L.append (A.captures f) (A.parameters f)) values)))
      };
      let {
        requested =
          L.zipWith (requestedMode facts counters indices narrow)
            (L.append (A.captures f) (A.parameters f))
            values
      };
      variants <- gets kernelWorkers;
      let {
        overflow =
          (specialized requested &&
           (L.not (S.member compareKernel ((,) name requested) variants) &&
            (variantCount name variants >= 8)))
      };
      actual <-
        if overflow
        then L.mapM
               (\value ->
                  do {
                    pointer <- boxed value;
                    cgPure (Boxed pointer)
                  })
               values
        else cgPure values;
      code <-
        kernelWorker name f (if overflow then L.replicate (L.length values) General else requested);
      cgPure ((,) code actual)
    };
  zeroTested :: IR.CoreExpr -> Set XName;
  zeroTested expression =
    case O.applications expression of {
      (,) (IR.CPrim PEqInt) ((:) (IR.CVar n) ((:) (IR.CInt zero) [])) ->
        if (zero == 0) then S.singleton n else zeroTestedChildren expression;
      (,) (IR.CPrim PEqInt) ((:) (IR.CInt zero) ((:) (IR.CVar n) [])) ->
        if (zero == 0) then S.singleton n else zeroTestedChildren expression;
      _ -> zeroTestedChildren expression
    };
  zeroTestedChildren :: IR.CoreExpr -> Set XName;
  zeroTestedChildren expression =
    case expression of {
      IR.CLam _ _ b -> zeroTested b;
      IR.CApp a b -> S.union O.compareName (zeroTested a) (zeroTested b);
      IR.CLet _ _ a b -> S.union O.compareName (zeroTested a) (zeroTested b);
      IR.CLetRec _ b -> zeroTested b;
      _ -> S.empty
    };
  integerPositions :: Primitive -> [] Int;
  integerPositions p =
    case p of {
      PAddInt -> args2 0 1;
      PSubInt -> args2 0 1;
      PMulInt -> args2 0 1;
      PQuotInt -> args2 0 1;
      PRemInt -> args2 0 1;
      PAndInt -> args2 0 1;
      POrInt -> args2 0 1;
      PXorInt -> args2 0 1;
      PShiftLInt -> args2 0 1;
      PShiftRInt -> args2 0 1;
      PUnsignedShiftRInt -> args2 0 1;
      PEqInt -> args2 0 1;
      PLtInt -> args2 0 1;
      PUnsignedLtInt -> args2 0 1;
      PCountLeadingZerosInt -> args1 0;
      PCountTrailingZerosInt -> args1 0;
      PPopCountInt -> args1 0;
      PNewIntArray -> args2 0 1;
      PNewByteArray -> args2 0 1;
      PIntToDouble -> args1 0;
      PNewDoubleArray -> args1 0;
      PReadIntArray -> args1 1;
      PReadDoubleArray -> args1 1;
      PReadByteArray -> args1 1;
      PReadIntTable -> args1 1;
      PWriteDoubleArray -> args1 1;
      PWriteIntArray -> args2 1 2;
      PWriteByteArray -> args2 1 2;
      PWriteIntTable -> args2 1 2;
      PPutBytes -> args2 1 2;
      _ -> []
    };
  integerParameters :: IR.CoreExpr -> Set XName;
  integerParameters expression =
    let {
      direct =
        case O.applications expression of {
          (,) (IR.CPrim p) args ->
            S.fromList O.compareName
              (L.concatMap
                 (\entry ->
                    case entry of {
                      (,) index value ->
                        case value of {
                          IR.CVar name ->
                            if L.elem eqInt index (integerPositions p) then args1 name else [];
                          _ -> []
                        }
                    })
                 (L.zip (L.range 0 (L.length args - 1)) args));
          _ -> S.empty
        }
    } in
    S.union O.compareName direct
      (case expression of {
         IR.CLam _ _ b -> integerParameters b;
         IR.CApp a b -> S.union O.compareName (integerParameters a) (integerParameters b);
         IR.CLet _ _ a b -> S.union O.compareName (integerParameters a) (integerParameters b);
         IR.CLetRec _ b -> integerParameters b;
         _ -> S.empty
       });
  primitives :: IR.CoreExpr -> [] Primitive;
  primitives expression =
    case expression of {
      IR.CPrim p -> args1 p;
      IR.CLam _ _ b -> primitives b;
      IR.CApp a b -> L.append (primitives a) (primitives b);
      IR.CLet _ _ a b -> L.append (primitives a) (primitives b);
      IR.CLetRec _ b -> primitives b;
      _ -> []
    };
  indexOperation :: Primitive -> Bool;
  indexOperation p =
    case p of {
      PReadByteArray -> True;
      PWriteByteArray -> True;
      PReadIntArray -> True;
      PWriteIntArray -> True;
      _ -> False
    };
  nonIndexOperation :: Primitive -> Bool;
  nonIndexOperation p =
    case p of {
      PReadIntTable -> True;
      PWriteIntTable -> True;
      PAddDouble -> True;
      PSubDouble -> True;
      PMulDouble -> True;
      PDivDouble -> True;
      PSqrtDouble -> True;
      PIntToDouble -> True;
      PReadDoubleArray -> True;
      PWriteDoubleArray -> True;
      _ -> False
    };
  indexLoop :: IR.CoreExpr -> Bool;
  indexLoop expression =
    let {
      operations = primitives expression
    } in
    (L.any indexOperation operations && L.not (L.any nonIndexOperation operations));
  modeSuffix :: NativeMode -> String;
  modeSuffix mode =
    case mode of {
      General -> "p";
      UnboxedDouble -> "d";
      NonnegativeInt -> "n";
      SmallIndex -> "i"
    };
  registerScalar :: NativeMode -> String -> Scalar;
  registerScalar mode register = if (modeCode mode == 1) then Floating register else Boxed register;
  kernelWorker :: XName -> A.WorkerFunction -> [] NativeMode -> Build String;
  kernelWorker name f modes =
    do {
      let {
        symbol =
          ("@mlf.numeric." ++
           (showInt (O.nameId name) ++
            (if specialized modes then ("." ++ L.concatStrings (L.map modeSuffix modes)) else "")))
      };
      let {
        names = L.append (A.captures f) (A.parameters f)
      };
      let {
        registers = L.map (\i -> ("%a" ++ showInt i)) (L.range 0 (L.length names - 1))
      };
      let {
        key = (,) name modes
      };
      seen <- gets (\state -> S.member compareKernel key (kernelWorkers state));
      if seen
      then cgPure ()
      else do {
             modify
               (\state ->
                  withKernelWorkers (S.insert compareKernel key (kernelWorkers state)) state);
             let {
               values = L.zipWith registerScalar modes registers
             };
             definitionBody symbol (L.map scalarArgument values)
               (kernelWorkerBody name f modes names registers values)
           };
      cgPure symbol
    };
  kernelWorkerBody :: XName ->
                      A.WorkerFunction ->
                      [] NativeMode -> [] XName -> [] String -> [] Scalar -> Build ();
  kernelWorkerBody name f modes names registers values =
    do {
      collects <- gets (\state -> S.member O.compareName name (collectingKernels state));
      if collects
      then do {
             let {
               roots =
                 L.concatMap
                   (\entry ->
                      case entry of {
                        (,) mode register -> if (modeCode mode == 1) then [] else args1 register
                      })
                   (L.zip modes registers)
             };
             slots <- rootSlots roots;
             emit
               ("  call void @mlf_gc_check(" ++
                (number (L.length roots) ++ (", ptr " ++ (slots ++ ")"))))
           }
      else cgPure ();
      L.mapM_
        (\entry ->
           case entry of {
             (,) mode register ->
               case mode of {
                 NonnegativeInt -> recordRange register ((,) 0 4611686018427387903);
                 SmallIndex -> recordRange register ((,) 0 2147483647);
                 _ -> cgPure ()
               }
           })
        (L.zip modes registers);
      let {
        scope = M.fromList O.compareName (L.zip names values)
      };
      let {
        integers = integerParameters (A.functionBody f)
      };
      let {
        narrow =
          L.concatMap
            (\entry ->
               case entry of {
                 (,) index ((,) name mode) ->
                   if (S.member O.compareName name integers &&
                       ((modeCode mode == 0) || (modeCode mode == 2)))
                   then args1 index
                   else []
               })
            (L.zip (L.range 0 (L.length names - 1)) (L.zip names modes))
      };
      let {
        narrowed =
          L.map
            (\entry ->
               case entry of {
                 (,) index mode -> if L.elem eqInt index narrow then SmallIndex else mode
               })
            (L.zip (L.range 0 (L.length modes - 1)) modes)
      };
      let {
        ordinary = executeNumericReturn modes scope (A.functionBody f)
      };
      let {
        copy = K.byteCopy name f
      };
      let {
        body =
          case copy of {
            Just ns -> copyBytesReturn scope ns ordinary;
            Nothing -> ordinary
          }
      };
      variants <- gets kernelWorkers;
      let {
        allowed =
          (S.member compareKernel ((,) name narrowed) variants || (variantCount name variants < 8))
      };
      if (L.isJust copy ||
          (collects || (L.not (indexLoop (A.functionBody f)) || (L.null narrow || L.not allowed))))
      then body
      else do {
             tests <-
               L.mapM
                 (\index ->
                    do {
                      bits <- result ("ptrtoint ptr " ++ (L.index registers index ++ " to i64"));
                      low <- result ("and i64 " ++ (bits ++ ", 1"));
                      tag <- result ("icmp ne i64 " ++ (low ++ ", 0"));
                      range <- result ("icmp ult i64 " ++ (bits ++ ", 4294967296"));
                      result ("and i1 " ++ (tag ++ (", " ++ range)))
                    })
                 narrow;
             ready <- L.foldM (\a b -> result ("and i1 " ++ (a ++ (", " ++ b)))) "true" tests;
             fast <- fresh "range.fast.";
             slow <- fresh "range.general.";
             emit ("  br i1 " ++ (ready ++ (", label %" ++ (fast ++ (", label %" ++ slow)))));
             label fast;
             code <- kernelWorker name f narrowed;
             value <-
               mustTailPointer code (L.map scalarArgument values);
             emit ("  ret ptr " ++ value);
             label slow;
             body
           }
    };
  numericValue :: Map XName Scalar -> XName -> Build Scalar;
  numericValue scope name =
    case M.lookup O.compareName name scope of {
      Just value -> cgPure value;
      Nothing -> do {
        state <- get;
        case lookupStaticString state name of {
          Just text -> scalarAtom (IR.CString text);
          Nothing -> failure ("LLVM numeric region unbound identity: " ++ showInt (O.nameId name))
        }
      }
    };
  numericBoxed :: Map XName Scalar -> XName -> Build String;
  numericBoxed scope name =
    do {
      value <- numericValue scope name;
      boxed value
    };
  rootSlots :: [] String -> Build String;
  rootSlots roots =
    if L.null roots
    then cgPure "null"
    else do {
           slots <- result ("alloca [" ++ (showInt (L.length roots) ++ " x ptr], align 8"));
           L.mapM_
             (\entry ->
                case entry of {
                  (,) i value ->
                    do {
                      slot <-
                        result ("getelementptr ptr, ptr " ++ (slots ++ (", i64 " ++ showInt i)));
                      emit ("  store ptr " ++ (value ++ (", ptr " ++ (slot ++ ", align 8"))))
                    }
                })
             (L.zip (L.range 0 (L.length roots - 1)) roots);
           cgPure slots
         };
  withNumericRoots :: forall a. XName -> Map XName Scalar -> Build a -> Build a;
  withNumericRoots name scope action =
    do {
      collects <- gets (\state -> S.member O.compareName name (collectingKernels state));
      if L.not collects
      then action
      else do {
             let {
               roots =
                 S.toList
                   (S.fromList compareString
                      (L.concatMap
                         (\scalar ->
                            case scalar of {
                              Boxed v -> args1 v;
                              Floating v -> []
                            })
                         (M.elems scope)))
             };
             slots <- rootSlots roots;
             frame <- result "alloca [3 x ptr], align 8";
             emit
               ("  call void @mlf_roots_enter(ptr " ++
                (frame ++ (", " ++ (number (L.length roots) ++ (", ptr " ++ (slots ++ ")"))))));
             value <- action;
             emit ("  call void @mlf_roots_leave(ptr " ++ (frame ++ ")"));
             cgPure value
           }
    };
  numericCondition :: Scalar -> Build String;
  numericCondition value =
    do {
      pointer <- boxed value;
      result ("icmp eq ptr " ++ (pointer ++ (", " ++ immediate 6)))
    };
  numericChoose :: String -> Build Scalar -> Build Scalar -> Build Scalar;
  numericChoose condition yes no =
    do {
      value <-
        choose "ptr" condition
          (do {
             value <- yes;
             boxed value
           })
          (do {
             value <- no;
             boxed value
           });
      cgPure (Boxed value)
    };
  numericBranch :: Map XName Scalar -> IR.CoreExpr -> Build Scalar -> Build Scalar -> Build Scalar;
  numericBranch scope expression yes no =
    do {
      value <- scalarValue scope expression;
      condition <- numericCondition value;
      numericChoose condition
        (do {
           refineNumeric scope expression True;
           yes
         })
        (do {
           refineNumeric scope expression False;
           no
         })
    };
  numericReference :: Map XName Scalar -> IR.CoreExpr -> Maybe String;
  numericReference scope expression =
    case expression of {
      IR.CVar n ->
        case M.lookup O.compareName n scope of {
          Just (Boxed v) -> Just v;
          _ -> Nothing
        };
      IR.CInt n ->
        if ((n >= (0 - 4611686018427387904)) && (n < 4611686018427387904))
        then Just (immediate ((n * 2) + 1))
        else Nothing;
      _ -> Nothing
    };
  validRange :: (,) Int Int -> Bool;
  validRange ((,) lo hi) = (lo <= hi);
  refineEndpoint :: Map XName Scalar -> Bool -> XName -> Int -> Build ();
  refineEndpoint scope truth name k =
    case M.lookup O.compareName name scope of {
      Just (Boxed v) ->
        do {
          bounds <- gets (\state -> M.lookup compareString v (scalarRanges state));
          case bounds of {
            Just ((,) lo hi) ->
              do {
                let {
                  next =
                    if truth
                    then (,) (L.max lo k) (L.min hi k)
                    else if (k == lo)
                         then (,) (lo + 1) hi
                         else if (k == hi) then (,) lo (hi - 1) else (,) lo hi
                };
                if validRange next then recordRange v next else cgPure ()
              };
            Nothing -> cgPure ()
          }
        };
      _ -> cgPure ()
    };
  refineNumeric :: Map XName Scalar -> IR.CoreExpr -> Bool -> Build ();
  refineNumeric scope expression truth =
    case O.applications expression of {
      (,) (IR.CPrim PEqInt) ((:) (IR.CVar n) ((:) (IR.CInt k) [])) ->
        refineEndpoint scope truth n k;
      (,) (IR.CPrim PEqInt) ((:) (IR.CInt k) ((:) (IR.CVar n) [])) ->
        refineEndpoint scope truth n k;
      (,) (IR.CPrim PLtInt) ((:) a ((:) b [])) ->
        case numericReference scope a of {
          Nothing -> cgPure ();
          Just x ->
            case numericReference scope b of {
              Nothing -> cgPure ();
              Just y ->
                do {
                  facts <- gets scalarRanges;
                  case M.lookup compareString x facts of {
                    Nothing -> cgPure ();
                    Just ((,) lo hi) ->
                      case M.lookup compareString y facts of {
                        Nothing -> cgPure ();
                        Just ((,) lo2 hi2) ->
                          do {
                            let {
                              xs =
                                if truth
                                then (,) lo (L.min hi (hi2 - 1))
                                else (,) (L.max lo lo2) hi
                            };
                            let {
                              ys =
                                if truth
                                then (,) (L.max lo2 (lo + 1)) hi2
                                else (,) lo2 (L.min hi2 hi)
                            };
                            if validRange xs then recordRange x xs else cgPure ();
                            if validRange ys then recordRange y ys else cgPure ()
                          }
                      }
                  }
                }
            }
        };
      _ -> cgPure ()
    };
  executeNumericReturn :: [] NativeMode -> Map XName Scalar -> IR.CoreExpr -> Build ();
  executeNumericReturn modes scope expression =
    case tableUpdate expression of {
      Just update ->
        do {
          next <- executeTableUpdate scope update;
          case next of {
            (,) local rest -> executeNumericReturn modes local rest
          }
        };
      Nothing ->
        case expression of {
          IR.CLet n _ a b ->
            do {
              value <- scalarValue scope a;
              executeNumericReturn modes (M.insert O.compareName n value scope) b
            };
          IR.CLetRec _ b -> executeNumericReturn modes scope b;
          _ -> executeNumericReturnApplication modes scope expression
        }
    };
  executeNumericReturnApplication :: [] NativeMode -> Map XName Scalar -> IR.CoreExpr -> Build ();
  executeNumericReturnApplication modes scope expression =
    case O.applications expression of {
      (,) (IR.CPrim PIOBind) ((:) a ((:) lam [])) ->
        case lam of {
          IR.CLam n _ b ->
            do {
              value <- executeNumeric scope a;
              executeNumericReturn modes (M.insert O.compareName n value scope) b
            };
          _ ->
            do {
              value <- executeNumeric scope expression;
              pointer <- boxed value;
              emit ("  ret ptr " ++ pointer)
            }
        };
      (,) (IR.CPrim PIfThenElse) ((:) c ((:) a ((:) b []))) ->
        do {
          value <- scalarValue scope c;
          condition <- numericCondition value;
          before <- get;
          yes <- fresh "tail.yes.";
          no <- fresh "tail.no.";
          emit ("  br i1 " ++ (condition ++ (", label %" ++ (yes ++ (", label %" ++ no)))));
          label yes;
          refineNumeric scope c True;
          executeNumericReturn modes scope a;
          modify
            (\state ->
               withScalarRanges (scalarRanges before)
                 (withArrayViews (arrayViews before)
                    (withUnboxedDoubles (unboxedDoubles before)
                       (withForcedValues (forcedValues before) state))));
          label no;
          refineNumeric scope c False;
          executeNumericReturn modes scope b
        };
      (,) (IR.CVar name) args ->
        do {
          fs <- gets functions;
          case M.lookup O.compareName name fs of {
            Nothing -> failure "LLVM missing numeric tail function";
            Just f ->
              do {
                captured <- L.mapM (numericValue scope) (A.captures f);
                values <- L.mapM (scalarValue scope) args;
                invocation <- kernelCall name f (L.append captured values);
                case invocation of {
                  (,) code actual ->
                    do {
                      let {
                        marker =
                          if L.eqList equalBool (L.map (\mode -> (modeCode mode == 1)) modes)
                               (L.map isFloating actual)
                          then "musttail "
                          else ""
                      };
                      value <-
                        result
                          (marker ++
                           ("call ptr " ++
                            (code ++
                             ("(" ++ (L.intercalate ", " (L.map scalarArgument actual) ++ ")")))));
                      emit ("  ret ptr " ++ value)
                    }
                }
              }
          }
        };
      _ ->
        do {
          value <- executeNumeric scope expression;
          pointer <- boxed value;
          emit ("  ret ptr " ++ pointer)
        }
    };
  equalBool :: Bool -> Bool -> Bool;
  equalBool a b = if a then b else L.not b;
  scalarValue :: Map XName Scalar -> IR.CoreExpr -> Build Scalar;
  scalarValue scope expression =
    case expression of {
      IR.CVar n -> numericValue scope n;
      IR.CInt n ->
        do {
          value <- literalInteger n;
          if ((n >= (0 - 4611686018427387904)) && (n < 4611686018427387904))
          then recordRange value ((,) n n)
          else cgPure ();
          cgPure (Boxed value)
        };
      IR.CDouble n -> cgPure (Floating (doubleLiteral n));
      IR.CLet n _ a b ->
        do {
          value <- scalarValue scope a;
          scalarValue (M.insert O.compareName n value scope) b
        };
      _ -> scalarApplication scope expression
    };
  scalarApplication :: Map XName Scalar -> IR.CoreExpr -> Build Scalar;
  scalarApplication scope expression =
    case O.applications expression of {
      (,) (IR.CPrim PAddInt) ((:) a ((:) b [])) ->
        if isZero b
        then scalarValue scope a
        else if isZero a then scalarValue scope b else scalarGeneralApplication scope expression;
      (,) (IR.CPrim PSubInt) ((:) a ((:) (IR.CInt zero) [])) ->
        if (zero == 0) then scalarValue scope a else scalarGeneralApplication scope expression;
      (,) (IR.CPrim PEqInt) ((:) (IR.CVar a) ((:) (IR.CVar b) [])) ->
        if O.eqName a b
        then cgPure (Boxed (immediate 6))
        else scalarGeneralApplication scope expression;
      _ -> scalarGeneralApplication scope expression
    };
  isZero :: IR.CoreExpr -> Bool;
  isZero expression =
    case expression of {
      IR.CInt n -> (n == 0);
      _ -> False
    };
  scalarGeneralApplication :: Map XName Scalar -> IR.CoreExpr -> Build Scalar;
  scalarGeneralApplication scope expression =
    case O.applications expression of {
      (,) (IR.CPrim PIfThenElse) ((:) c ((:) a ((:) b []))) ->
        numericBranch scope c (scalarValue scope a) (scalarValue scope b);
      (,) (IR.CPrim p) args ->
        do {
          values <- L.mapM (scalarValue scope) args;
          scalarPrimitive p values
        };
      (,) (IR.CVar n) args ->
        do {
          fs <- gets functions;
          case M.lookup O.compareName n fs of {
            Nothing -> failure "LLVM missing numeric function";
            Just f ->
              do {
                values <- L.mapM (scalarValue scope) args;
                scalarValue
                  (M.union O.compareName (M.fromList O.compareName (L.zip (A.parameters f) values))
                     scope)
                  (A.functionBody f)
              }
          }
        };
      (,) (IR.CCon c) args ->
        if L.null args
        then scalarAtom expression
        else do {
               values <- L.mapM (scalarBoxed scope) args;
               constructor <- lookupConstructor c;
               case constructor of {
                 (,) tag arity ->
                   do {
                     value <-
                       if (arity == L.length args)
                       then constructorValue tag values
                       else do {
                              initial <-
                                call "@mlf_constructor" (args2 (number tag) (number arity));
                              L.foldM
                                (\f a ->
                                   do {
                                     app <- callPrivateHelper "@mlf.application.inline" (args2 (pointer f) (pointer a));
                                     forceValue app
                                   })
                                initial
                                values
                            };
                     cgPure (Boxed value)
                   }
               }
             };
      _ -> scalarAtom expression
    };
  scalarBoxed :: Map XName Scalar -> IR.CoreExpr -> Build String;
  scalarBoxed scope expression =
    do {
      value <- scalarValue scope expression;
      boxed value
    };
  scalarAtom :: IR.CoreExpr -> Build Scalar;
  scalarAtom expression =
    case expression of {
      IR.CBool b -> cgPure (Boxed (immediate (if b then 6 else 2)));
      IR.CString text ->
        do {
          literal <- stringConstant text;
          value <- call "@mlf_string" (args2 (pointer (L.fst literal)) (number (L.snd literal)));
          cgPure (Boxed value)
        };
      IR.CCon c ->
        do {
          constructor <- lookupConstructor c;
          case constructor of {
            (,) tag arity ->
              if (arity == 0)
              then cgPure (Boxed (immediate ((tag * 8) + 4)))
              else do {
                     value <- call "@mlf_constructor" (args2 (number tag) (number arity));
                     cgPure (Boxed value)
                   }
          }
        };
      IR.CInt n ->
        do {
          value <- literalInteger n;
          cgPure (Boxed value)
        };
      IR.CDouble n -> cgPure (Floating (doubleLiteral n));
      _ -> failure "LLVM unsupported scalar in numeric region"
    };
  scalarPrimitive :: Primitive -> [] Scalar -> Build Scalar;
  scalarPrimitive p values =
    case values of {
      (:) a [] ->
        case p of {
          PIntToDouble ->
            do {
              value <- boxed a;
              bits <- result ("ptrtoint ptr " ++ (value ++ " to i64"));
              low <- result ("and i64 " ++ (bits ++ ", 1"));
              tag <- result ("icmp ne i64 " ++ (low ++ ", 0"));
              answer <-
                choose "double" tag
                  (do {
                     untagged <- result ("ashr i64 " ++ (bits ++ ", 1"));
                     result ("sitofp i64 " ++ (untagged ++ " to double"))
                   })
                  (result ("call double @mlf_int_to_double(ptr " ++ (value ++ ")")));
              cgPure (Floating answer)
            };
          PSqrtDouble ->
            do {
              x <- floating a;
              value <- result ("call double @llvm.sqrt.f64(double " ++ (x ++ ")"));
              cgPure (Floating value)
            };
          _ -> scalarPrimitiveFallback p values
        };
      (:) a ((:) b []) ->
        if doubleBinary p then scalarDoubleBinary p a b else scalarPrimitiveFallback p values;
      _ -> scalarPrimitiveFallback p values
    };
  doubleBinary :: Primitive -> Bool;
  doubleBinary p =
    case p of {
      PAddDouble -> True;
      PSubDouble -> True;
      PMulDouble -> True;
      PDivDouble -> True;
      PEqDouble -> True;
      PLtDouble -> True;
      _ -> False
    };
  scalarDoubleBinary :: Primitive -> Scalar -> Scalar -> Build Scalar;
  scalarDoubleBinary p a b =
    do {
      x <- floating a;
      y <- floating b;
      if ((P.primitiveCode p == 23) || (P.primitiveCode p == 24))
      then do {
             test <-
               result
                 ("fcmp " ++
                  ((if (P.primitiveCode p == 23) then "oeq" else "olt") ++
                   (" double " ++ (x ++ (", " ++ y)))));
             value <-
               result
                 ("select i1 " ++
                  (test ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))));
             cgPure (Boxed value)
           }
      else do {
             let {
               op =
                 case p of {
                   PAddDouble -> "fadd";
                   PSubDouble -> "fsub";
                   PMulDouble -> "fmul";
                   _ -> "fdiv"
                 }
             };
             value <- result (op ++ (" double " ++ (x ++ (", " ++ y))));
             cgPure (Floating value)
           }
    };
  scalarPrimitiveFallback :: Primitive -> [] Scalar -> Build Scalar;
  scalarPrimitiveFallback p values =
    do {
      pointers <- L.mapM boxed values;
      result <-
        case pointers of {
          (:) a ((:) b []) ->
            case p of {
              PAddInt -> numericInteger p a b;
              PSubInt -> numericInteger p a b;
              PEqInt -> numericInteger p a b;
              PLtInt -> numericInteger p a b;
              PUnsignedLtInt -> numericUnsignedLt a b;
              PMulInt -> numericProduct p a b;
              PQuotInt -> numericProduct p a b;
              PRemInt -> numericProduct p a b;
              PAndInt -> numericBitwise p a b;
              POrInt -> numericBitwise p a b;
              PXorInt -> numericBitwise p a b;
              PShiftLInt -> numericShift p a b;
              PShiftRInt -> numericShift p a b;
              PUnsignedShiftRInt -> numericShift p a b;
              _ -> numericPrimitiveCall p pointers
            };
          (:) a [] ->
            case p of {
              PCountLeadingZerosInt -> numericBitCount p a;
              PCountTrailingZerosInt -> numericBitCount p a;
              PPopCountInt -> numericBitCount p a;
              _ -> numericPrimitiveCall p pointers
            };
          _ -> numericPrimitiveCall p pointers
        };
      cgPure (Boxed result)
    };
  numericPrimitiveCall :: Primitive -> [] String -> Build String;
  numericPrimitiveCall p pointers =
    call ("@mlf_prim" ++ showInt (L.length pointers))
      ((:) (number (P.primitiveCode p)) (L.map pointer pointers));
  executeNumeric :: Map XName Scalar -> IR.CoreExpr -> Build Scalar;
  executeNumeric scope expression =
    case tableUpdate expression of {
      Just update ->
        do {
          next <- executeTableUpdate scope update;
          case next of {
            (,) local rest -> executeNumeric local rest
          }
        };
      Nothing ->
        case expression of {
          IR.CLet n _ a b ->
            do {
              value <- scalarValue scope a;
              executeNumeric (M.insert O.compareName n value scope) b
            };
          IR.CLetRec _ b -> executeNumeric scope b;
          _ -> executeNumericApplication scope expression
        }
    };
  executeNumericApplication :: Map XName Scalar -> IR.CoreExpr -> Build Scalar;
  executeNumericApplication scope expression =
    case O.applications expression of {
      (,) (IR.CPrim PIOBind) ((:) a ((:) lam [])) ->
        case lam of {
          IR.CLam n _ b ->
            do {
              value <- executeNumeric scope a;
              executeNumeric (M.insert O.compareName n value scope) b
            };
          _ -> failure "LLVM unsupported numeric IO region"
        };
      (,) (IR.CPrim PIOReturn) ((:) a []) -> scalarValue scope a;
      (,) (IR.CPrim PIfThenElse) ((:) c ((:) a ((:) b []))) ->
        numericBranch scope c (executeNumeric scope a) (executeNumeric scope b);
      (,) (IR.CVar name) args ->
        do {
          fs <- gets functions;
          case M.lookup O.compareName name fs of {
            Nothing -> failure "LLVM missing numeric function";
            Just f ->
              do {
                captured <- L.mapM (numericValue scope) (A.captures f);
                values <- L.mapM (scalarValue scope) args;
                value <-
                  withNumericRoots name scope (invokeKernel name f (L.append captured values));
                cgPure (Boxed value)
              }
          }
        };
      (,) (IR.CPrim p) args ->
        if arrayOperation p
        then executeArray scope p args
        else case p of {
               PReadIntTable -> executeTable scope p args;
               PWriteIntTable -> executeTable scope p args;
               PGetByteLine -> executeAllocation scope p args;
               PNewByteArray -> executeAllocation scope p args;
               PNewIntArray -> executeAllocation scope p args;
               PNewDoubleArray -> executeAllocation scope p args;
               PByteArrayFromString -> executeAllocation scope p args;
               PPutBytes -> executeAllocation scope p args;
               PNewIntTable -> executeAllocation scope p args;
               _ -> failure "LLVM unsupported numeric IO region"
             };
      _ -> failure "LLVM unsupported numeric IO region"
    };
  arrayOperation :: Primitive -> Bool;
  arrayOperation p =
    case p of {
      PReadIntArray -> True;
      PReadDoubleArray -> True;
      PWriteIntArray -> True;
      PWriteDoubleArray -> True;
      PLengthIntArray -> True;
      PLengthDoubleArray -> True;
      PReadByteArray -> True;
      PWriteByteArray -> True;
      PLengthByteArray -> True;
      _ -> False
    };
  lengthOperation :: Primitive -> Bool;
  lengthOperation p =
    case p of {
      PLengthIntArray -> True;
      PLengthDoubleArray -> True;
      PLengthByteArray -> True;
      _ -> False
    };
  executeArray :: Map XName Scalar -> Primitive -> [] IR.CoreExpr -> Build Scalar;
  executeArray scope p args =
    case args of {
      [] -> failure "LLVM missing array operand";
      (:) arrayExpr rest ->
        do {
          arrayVal <- scalarValue scope arrayExpr;
          array <- boxed arrayVal;
          view <- arrayView array;
          case view of {
            (,) len cells ->
              if lengthOperation p
              then do {
                     shift <- result ("shl i64 " ++ (len ++ ", 1"));
                     bits <- result ("or i64 " ++ (shift ++ ", 1"));
                     value <- result ("inttoptr i64 " ++ (bits ++ " to ptr"));
                     cgPure (Boxed value)
                   }
              else case rest of {
                     [] -> failure "LLVM missing array index operand";
                     (:) indexExpr tailArgs ->
                       do {
                         indexVal <- scalarValue scope indexExpr;
                         index <- boxed indexVal;
                         bits <- result ("ptrtoint ptr " ++ (index ++ " to i64"));
                         i <- result ("ashr i64 " ++ (bits ++ ", 1"));
                         low <- result ("and i64 " ++ (bits ++ ", 1"));
                         tag <- result ("icmp ne i64 " ++ (low ++ ", 0"));
                         bounds <- result ("icmp ult i64 " ++ (i ++ (", " ++ len)));
                         ok <- result ("and i1 " ++ (tag ++ (", " ++ bounds)));
                         valid <- fresh "array.valid.";
                         invalid <- fresh "array.invalid.";
                         emit ("  br i1 " ++ (ok ++ (", label %" ++ (valid ++ (", label %" ++ invalid)))));
                         label invalid;
                         emit "  call void @mlf_bounds_failure()";
                         emit "  unreachable";
                         label valid;
                         recordRange index ((,) 0 1152921504606846974);
                         let {
                           byteArray = ((P.primitiveCode p == 36) || (P.primitiveCode p == 37))
                         };
                         address <-
                           result
                             ("getelementptr " ++
                              ((if byteArray then "i8" else "i64") ++
                               (", ptr " ++ (cells ++ (", i64 " ++ i)))));
                         executeArrayCell scope p tailArgs address
                       }
                   }
          }
        }
    };
  executeArrayCell :: Map XName Scalar -> Primitive -> [] IR.CoreExpr -> String -> Build Scalar;
  executeArrayCell scope p tailArgs address =
    case p of {
      PReadByteArray ->
        do {
          x <- result ("load i8, ptr " ++ (address ++ ", align 1, !tbaa !4"));
          wide <- result ("zext i8 " ++ (x ++ " to i64"));
          shifted <- result ("shl i64 " ++ (wide ++ ", 1"));
          tagged <- result ("or i64 " ++ (shifted ++ ", 1"));
          value <- result ("inttoptr i64 " ++ (tagged ++ " to ptr"));
          recordRange value ((,) 0 255);
          cgPure (Boxed value)
        };
      PWriteByteArray ->
        case tailArgs of {
          (:) valExpr _ ->
            do {
              val <- scalarValue scope valExpr;
              value <- boxed val;
              x <- numericByte value;
              emit ("  store i8 " ++ (x ++ (", ptr " ++ (address ++ ", align 1, !tbaa !4"))));
              cgPure (Boxed (immediate 12))
            };
          [] -> failure "LLVM missing array write operand"
        };
      PReadDoubleArray ->
        do {
          value <- result ("load double, ptr " ++ (address ++ ", align 8, !tbaa !4"));
          cgPure (Floating value)
        };
      PReadIntArray ->
        do {
          value <- result ("load ptr, ptr " ++ (address ++ ", align 8, !tbaa !4"));
          cgPure (Boxed value)
        };
      PWriteDoubleArray ->
        case tailArgs of {
          (:) valExpr _ ->
            do {
              val <- scalarValue scope valExpr;
              value <- floating val;
              emit ("  store double " ++ (value ++ (", ptr " ++ (address ++ ", align 8, !tbaa !4"))));
              cgPure (Boxed (immediate 12))
            };
          [] -> failure "LLVM missing array write operand"
        };
      -- PWriteIntArray: entry guard (@mlf.numeric.entry. -> @mlf_peek) and
      -- scalarValue induction guarantee the stored value is a canonical WHNF
      -- Int (63-bit tagged immediate or OldGen INTEGER; tag_nursery_eligible
      -- == 0), never a Nursery pointer, so no write barrier is needed.
      _ ->
        case tailArgs of {
          (:) valExpr _ ->
            do {
              val <- scalarValue scope valExpr;
              value <- boxed val;
              emit ("  store ptr " ++ (value ++ (", ptr " ++ (address ++ ", align 8, !tbaa !4"))));
              cgPure (Boxed (immediate 12))
            };
          [] -> failure "LLVM missing array write operand"
        }
    };
  executeTable :: Map XName Scalar -> Primitive -> [] IR.CoreExpr -> Build Scalar;
  executeTable scope p args =
    do {
      values <- L.mapM (scalarBoxed scope) args;
      value <-
        call (if (P.primitiveCode p == 43) then "@mlf_read_int_table" else "@mlf_write_int_table")
          (L.map pointer values);
      cgPure (Boxed value)
    };
  executeAllocation :: Map XName Scalar -> Primitive -> [] IR.CoreExpr -> Build Scalar;
  executeAllocation scope p args =
    do {
      values <- L.mapM (scalarBoxed scope) args;
      let {
        target =
          case p of {
            PGetByteLine -> (,) "@mlf_get_byte_line" [];
            PNewIntTable -> (,) "@mlf_new_int_table" [];
            PByteArrayFromString -> (,) "@mlf_bytes_from_string" [];
            PPutBytes -> (,) "@mlf_put_bytes" [];
            _ -> (,) "@mlf_new_array" (args1 (number (P.primitiveCode p)))
          }
      };
      value <-
        case target of {
          (,) symbol prefix -> call symbol (L.append prefix (L.map pointer values))
        };
      cgPure (Boxed value)
    };
  bindParts :: IR.CoreExpr -> Maybe ((,,) IR.CoreExpr XName IR.CoreExpr);
  bindParts expression =
    case O.applications expression of {
      (,) (IR.CPrim PIOBind) ((:) action ((:) lam [])) ->
        case lam of {
          IR.CLam name _ body -> Just ((,,) action name body);
          _ -> Nothing
        };
      _ -> Nothing
    };
  tableUpdate :: IR.CoreExpr -> Maybe TableUpdate;
  tableUpdate expression =
    case bindParts expression of {
      Nothing -> Nothing;
      Just ((,,) readAction old body) ->
        case O.applications readAction of {
          (,) (IR.CPrim PReadIntTable) ((:) table ((:) key [])) ->
            case bindParts body of {
              Nothing -> Nothing;
              Just ((,,) writeAction done rest) ->
                case O.applications writeAction of {
                  (,) (IR.CPrim PWriteIntTable) ((:) table2 ((:) key2 ((:) value []))) ->
                    if (X.equalErased table table2 && X.equalErased key key2)
                    then case O.applications value of {
                           (,) (IR.CPrim PAddInt) ((:) a ((:) b [])) ->
                             let {
                               delta =
                                 if X.equalErased a (IR.CVar old)
                                 then Just b
                                 else if X.equalErased b (IR.CVar old) then Just a else Nothing
                             } in
                             case delta of {
                               Nothing -> Nothing;
                               Just amount ->
                                 if S.member O.compareName old (O.free amount)
                                 then Nothing
                                 else Just (TableUpdate old table key amount done rest)
                             };
                           _ -> Nothing
                         }
                    else Nothing;
                  _ -> Nothing
                }
            };
          _ -> Nothing
        }
    };
  executeTableUpdate :: Map XName Scalar -> TableUpdate -> Build ((,) (Map XName Scalar) IR.CoreExpr);
  executeTableUpdate scope (TableUpdate old table key delta done rest) =
    do {
      values <- L.mapM (scalarBoxed scope) (args3 table key delta);
      previous <- call "@mlf_add_int_table" (L.map pointer values);
      cgPure
        ((,)
           (M.insert O.compareName done (Boxed (immediate 12))
              (M.insert O.compareName old (Boxed previous) scope))
           rest)
    };
  unboxInt64Value :: Map String ((,) Int Int) -> String -> String -> Build String;
  unboxInt64Value facts ptrVal bits =
    if M.member compareString ptrVal facts
    then result ("ashr i64 " ++ (bits ++ ", 1"))
    else do {
           low <- result ("and i64 " ++ (bits ++ ", 1"));
           isSmall <- result ("icmp ne i64 " ++ (low ++ ", 0"));
           choose "i64" isSmall (result ("ashr i64 " ++ (bits ++ ", 1"))) (loadWhnfAt "i64" ptrVal 8)
         };
  tryTagInt64OrSlow :: String -> Build String -> Build String;
  tryTagInt64OrSlow val slow =
    do {
      shl1 <- result ("shl i64 " ++ (val ++ ", 1"));
      back <- result ("ashr i64 " ++ (shl1 ++ ", 1"));
      fits <- result ("icmp eq i64 " ++ (back ++ (", " ++ val)));
      choose "ptr" fits
        (do {
           bits <- result ("or i64 " ++ (shl1 ++ ", 1"));
           result ("inttoptr i64 " ++ (bits ++ " to ptr"))
         })
        slow
    };
  numericAnd :: String -> String -> Build String;
  numericAnd a b = numericBitwise PAndInt a b;
  numericBitwise :: Primitive -> String -> String -> Build String;
  numericBitwise p a b =
    do {
      facts <- gets scalarRanges;
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
      let {
        knownSmall = M.member compareString a facts && M.member compareString b facts;
        opName =
          case p of {
            PAndInt -> "and";
            POrInt -> "or";
            _ -> "xor"
          };
        fast =
          case p of {
            PAndInt ->
              do {
                bits <- result ("and i64 " ++ (x ++ (", " ++ y)));
                result ("inttoptr i64 " ++ (bits ++ " to ptr"))
              };
            POrInt ->
              do {
                bits <- result ("or i64 " ++ (x ++ (", " ++ y)));
                result ("inttoptr i64 " ++ (bits ++ " to ptr"))
              };
            _ ->
              do {
                raw <- result ("xor i64 " ++ (x ++ (", " ++ y)));
                bits <- result ("or i64 " ++ (raw ++ ", 1"));
                result ("inttoptr i64 " ++ (bits ++ " to ptr"))
              }
          };
        boxedFast =
          do {
            u <- unboxInt64Value facts a x;
            v <- unboxInt64Value facts b y;
            raw <- result (opName ++ (" i64 " ++ (u ++ (", " ++ v))));
            tryTagInt64OrSlow raw (numericPrimitiveCall p (args2 a b))
          }
      };
      value <-
        if knownSmall
        then fast
        else if (P.primitiveCode p == 45)
             then do {
                    bits <- result ("and i64 " ++ (x ++ (", " ++ y)));
                    low <- result ("and i64 " ++ (bits ++ ", 1"));
                    tag <- result ("icmp ne i64 " ++ (low ++ ", 0"));
                    choose "ptr" tag (result ("inttoptr i64 " ++ (bits ++ " to ptr"))) boxedFast
                  }
             else checkedProduct x y fast boxedFast;
      if (P.primitiveCode p == 45)
      then do {
             let {
               bounds =
                 L.concatMap
                   (\v ->
                      case M.lookup compareString v facts of {
                        Just ((,) lo hi) -> if (lo >= 0) then args1 hi else [];
                        Nothing -> []
                      })
                   (args2 a b)
             };
             case bounds of {
               [] -> cgPure ();
               (:) first rest -> recordRange value ((,) 0 (L.foldl L.min first rest))
             }
           }
      else cgPure ();
      cgPure value
    };
  numericUnsignedLt :: String -> String -> Build String;
  numericUnsignedLt a b =
    do {
      facts <- gets scalarRanges;
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
      let {
        fast =
          do {
            cmp <- result ("icmp ult i64 " ++ (x ++ (", " ++ y)));
            result
              ("select i1 " ++
               (cmp ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
          };
        boxedFast =
          do {
            u <- unboxInt64Value facts a x;
            v <- unboxInt64Value facts b y;
            cmp <- result ("icmp ult i64 " ++ (u ++ (", " ++ v)));
            result
              ("select i1 " ++
               (cmp ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
          }
      };
      if (M.member compareString a facts && M.member compareString b facts)
      then fast
      else checkedProduct x y fast boxedFast
    };
  numericShift :: Primitive -> String -> String -> Build String;
  numericShift p a b =
    do {
      facts <- gets scalarRanges;
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
      let {
        slow = numericPrimitiveCall p (args2 a b);
        shiftOp =
          if (P.primitiveCode p == 110)
          then "shl"
          else if (P.primitiveCode p == 111) then "ashr" else "lshr";
        shiftSmallA sh =
          if (P.primitiveCode p == 111)
          then do {
                 shifted <- result ("ashr i64 " ++ (x ++ (", " ++ sh)));
                 bits <- result ("or i64 " ++ (shifted ++ ", 1"));
                 result ("inttoptr i64 " ++ (bits ++ " to ptr"))
               }
          else do {
                 u <- result ("ashr i64 " ++ (x ++ ", 1"));
                 shifted <- result (shiftOp ++ (" i64 " ++ (u ++ (", " ++ sh))));
                 tryTagInt64OrSlow shifted slow
               };
        shiftBoxedA sh =
          do {
            u <- loadWhnfAt "i64" a 8;
            shifted <- result (shiftOp ++ (" i64 " ++ (u ++ (", " ++ sh))));
            tryTagInt64OrSlow shifted slow
          };
        body =
          do {
            sh <- result ("ashr i64 " ++ (y ++ ", 1"));
            inRange <- result ("icmp ult i64 " ++ (sh ++ ", 64"));
            choose "ptr" inRange
              (if M.member compareString a facts
               then shiftSmallA sh
               else do {
                      lowA <- result ("and i64 " ++ (x ++ ", 1"));
                      smallA <- result ("icmp ne i64 " ++ (lowA ++ ", 0"));
                      choose "ptr" smallA (shiftSmallA sh) (shiftBoxedA sh)
                    })
              slow
          }
      };
      if M.member compareString b facts
      then body
      else do {
             lowB <- result ("and i64 " ++ (y ++ ", 1"));
             smallB <- result ("icmp ne i64 " ++ (lowB ++ ", 0"));
             choose "ptr" smallB body slow
           }
    };
  numericBitCount :: Primitive -> String -> Build String;
  numericBitCount p a =
    do {
      facts <- gets scalarRanges;
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      u <- unboxInt64Value facts a x;
      n <-
        case p of {
          PCountLeadingZerosInt ->
            result ("call i64 @llvm.ctlz.i64(i64 " ++ (u ++ ", i1 false)"));
          PCountTrailingZerosInt ->
            result ("call i64 @llvm.cttz.i64(i64 " ++ (u ++ ", i1 false)"));
          _ -> result ("call i64 @llvm.ctpop.i64(i64 " ++ (u ++ ")"))
        };
      value <- tagInteger n;
      recordRange value ((,) 0 64);
      cgPure value
    };
  numericByte :: String -> Build String;
  numericByte value =
    do {
      facts <- gets scalarRanges;
      bits <- result ("ptrtoint ptr " ++ (value ++ " to i64"));
      n <- result ("ashr i64 " ++ (bits ++ ", 1"));
      let {
        narrow = result ("trunc i64 " ++ (n ++ " to i8"))
      };
      let {
        proven =
          case M.lookup compareString value facts of {
            Just ((,) lo hi) -> ((lo >= 0) && (hi <= 255));
            Nothing -> False
          }
      };
      if proven
      then narrow
      else do {
             low <- result ("and i64 " ++ (bits ++ ", 1"));
             small <- result ("icmp ne i64 " ++ (low ++ ", 0"));
             bounds <- result ("icmp ult i64 " ++ (n ++ ", 256"));
             valid <- result ("and i1 " ++ (small ++ (", " ++ bounds)));
             choose "i8" valid narrow (result ("call i8 @mlf_byte(ptr " ++ (value ++ ")")))
           }
    };
  tagInteger :: String -> Build String;
  tagInteger value =
    do {
      shifted <- result ("shl i64 " ++ (value ++ ", 1"));
      bits <- result ("or i64 " ++ (shifted ++ ", 1"));
      result ("inttoptr i64 " ++ (bits ++ " to ptr"))
    };
  checkedProduct :: String -> String -> Build String -> Build String -> Build String;
  checkedProduct x y fast slow =
    do {
      both <- result ("and i64 " ++ (x ++ (", " ++ y)));
      low <- result ("and i64 " ++ (both ++ ", 1"));
      tag <- result ("icmp ne i64 " ++ (low ++ ", 0"));
      choose "ptr" tag fast slow
    };
  productFast :: Primitive -> String -> String -> Build String -> Build String;
  productFast p x y slow =
    do {
      i <- result ("ashr i64 " ++ (x ++ ", 1"));
      j <- result ("ashr i64 " ++ (y ++ ", 1"));
      if (P.primitiveCode p == 14)
      then do {
             pair <-
               result
                 ("call { i64, i1 } @llvm.smul.with.overflow.i64(i64 " ++
                  (i ++ (", i64 " ++ (j ++ ")"))));
             n <- result ("extractvalue { i64, i1 } " ++ (pair ++ ", 0"));
             overflow <- result ("extractvalue { i64, i1 } " ++ (pair ++ ", 1"));
             noOverflow <- result ("xor i1 " ++ (overflow ++ ", true"));
             lower <- result ("icmp sge i64 " ++ (n ++ ", -4611686018427387904"));
             upper <- result ("icmp sle i64 " ++ (n ++ ", 4611686018427387903"));
             bounds <- result ("and i1 " ++ (lower ++ (", " ++ upper)));
             fits <- result ("and i1 " ++ (bounds ++ (", " ++ noOverflow)));
             choose "ptr" fits (tagInteger n) slow
           }
      else do {
             nonzero <- result ("icmp ne i64 " ++ (j ++ ", 0"));
             smallest <- result ("icmp eq i64 " ++ (i ++ ", -4611686018427387904"));
             negativeOne <- result ("icmp eq i64 " ++ (j ++ ", -1"));
             promotion <- result ("and i1 " ++ (smallest ++ (", " ++ negativeOne)));
             noPromotion <- result ("xor i1 " ++ (promotion ++ ", true"));
             fits <- result ("and i1 " ++ (nonzero ++ (", " ++ noPromotion)));
             choose "ptr" fits
               (do {
                  value <-
                    result
                      ((if (P.primitiveCode p == 15) then "sdiv" else "srem") ++
                       (" i64 " ++ (i ++ (", " ++ j))));
                  tagInteger value
                })
               slow
           }
    };
  -- Analysis uses exact intermediates: wrapping endpoint products must never
  -- justify an LLVM nsw instruction or an unchecked immediate representation.
  integerRange :: Integer -> Integer -> (,) Int Int;
  integerRange lo hi =
    if ltInteger lo (intToInteger (-9223372036854775808)) ||
       ltInteger (intToInteger 9223372036854775807) hi
    then (,) (-9223372036854775808) 9223372036854775807
    else (,) (integerToInt lo) (integerToInt hi);
  minInteger a b = if ltInteger a b then a else b;
  maxInteger a b = if ltInteger a b then b else a;
  productBounds :: (,) Int Int -> (,) Int Int -> (,) Int Int;
  productBounds ((,) lo hi) ((,) lo2 hi2) =
    let {
      product a b = mulInteger (intToInteger a) (intToInteger b);
      first = product lo lo2;
      products = args4 first (product lo hi2) (product hi lo2) (product hi hi2)
    } in
    integerRange (L.foldl minInteger first products) (L.foldl maxInteger first products);
  smallBounds :: (,) Int Int -> Bool;
  smallBounds ((,) lo hi) = ((lo >= (0 - 4611686018427387904)) && (hi < 4611686018427387904));
  numericProduct :: Primitive -> String -> String -> Build String;
  numericProduct p a b = do {
    facts <- gets scalarRanges;
    case M.lookup compareString b facts of {
      Just bounds@((,) low high) ->
        if P.primitiveCode p /= 14 && low > 0 && smallBounds bounds
        then positiveDivision p a b (M.lookup compareString a facts) high
        else numericProductGeneral facts p a b;
      Nothing -> numericProductGeneral facts p a b
    }
  };
  -- A positive, compact divisor removes the zero and signed-overflow cases.
  -- The fallback still handles a boxed dividend. Both paths bound a signed
  -- remainder by the divisor, so its compact range survives their join.
  positiveDivision :: Primitive -> String -> String -> Maybe ((,) Int Int) -> Int -> Build String;
  positiveDivision p a b dividend maximum = do {
    let {
      remainder = P.primitiveCode p /= 15;
      divisor = if remainder then "srem" else "sdiv";
      compact = case dividend of { Just bounds -> smallBounds bounds; Nothing -> False }
    };
    x <- result ("ptrtoint ptr " ++ a ++ " to i64");
    y <- result ("ptrtoint ptr " ++ b ++ " to i64");
    let { fast = do {
      left <- result ("ashr i64 " ++ x ++ ", 1");
      right <- result ("ashr i64 " ++ y ++ ", 1");
      n <- result (divisor ++ " i64 " ++ left ++ ", " ++ right);
      tagInteger n
    } };
    value <- if compact then fast else do {
      low <- result ("and i64 " ++ x ++ ", 1");
      immediate <- result ("icmp ne i64 " ++ low ++ ", 0");
      choose "ptr" immediate fast (numericPrimitiveCall p (args2 a b))
    };
    if remainder then recordRange value ((,) (1 - maximum) (maximum - 1)) else case dividend of {
      Just ((,) low high) -> if compact then recordRange value ((,) (L.min 0 low) (L.max 0 high)) else cgPure ();
      Nothing -> cgPure ()
    };
    cgPure value
  };
  numericProductGeneral :: Map String ((,) Int Int) -> Primitive -> String -> String -> Build String;
  numericProductGeneral facts p a b =
    do {
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
      let {
        slow = numericPrimitiveCall p (args2 a b)
      };
      let {
        fast = productFast p x y slow
      };
      let {
        bound =
          if (P.primitiveCode p == 14)
          then case M.lookup compareString a facts of {
                 Nothing -> Nothing;
                 Just range1 ->
                   case M.lookup compareString b facts of {
                     Nothing -> Nothing;
                     Just range2 -> Just (productBounds range1 range2)
                   }
               }
          else Nothing
      };
      case bound of {
        Just bounds ->
          if smallBounds bounds
          then do {
                 i <- result ("ashr i64 " ++ (x ++ ", 1"));
                 j <- result ("ashr i64 " ++ (y ++ ", 1"));
                 multiplied <- result ("mul nsw i64 " ++ (i ++ (", " ++ j)));
                 value <- tagInteger multiplied;
                 recordRange value bounds;
                 cgPure value
               }
          else checkedProduct x y fast slow;
        Nothing -> checkedProduct x y fast slow
      }
    };
  integerBounds :: Primitive -> (,) Int Int -> (,) Int Int -> (,) Int Int;
  integerBounds p ((,) lo hi) ((,) lo2 hi2) =
    if (P.primitiveCode p == 8)
    then integerRange (addInteger (intToInteger lo) (intToInteger lo2))
                      (addInteger (intToInteger hi) (intToInteger hi2))
    else integerRange (subInteger (intToInteger lo) (intToInteger hi2))
                      (subInteger (intToInteger hi) (intToInteger lo2));
  numericInteger :: Primitive -> String -> String -> Build String;
  numericInteger p a b =
    do {
      facts <- gets scalarRanges;
      let {
        range =
          case M.lookup compareString a facts of {
            Nothing -> Nothing;
            Just range1 ->
              case M.lookup compareString b facts of {
                Nothing -> Nothing;
                Just range2 -> Just (integerBounds p range1 range2)
              }
          }
      };
      case range of {
        Nothing -> integerOperation p a b;
        Just bounds ->
          if ((P.primitiveCode p == 10) || ((P.primitiveCode p == 11) || smallBounds bounds))
          then do {
                 x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
                 y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
                 if ((P.primitiveCode p == 10) || (P.primitiveCode p == 11))
                 then do {
                        test <-
                          result
                            ("icmp " ++
                             ((if (P.primitiveCode p == 10) then "eq" else "slt") ++
                              (" i64 " ++ (x ++ (", " ++ y)))));
                        result
                          ("select i1 " ++
                           (test ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
                      }
                 else do {
                        offset <- result ("sub i64 " ++ (y ++ ", 1"));
                        bits <-
                          result
                            ((if (P.primitiveCode p == 8) then "add" else "sub") ++
                             (" nsw i64 " ++ (x ++ (", " ++ offset))));
                        value <- result ("inttoptr i64 " ++ (bits ++ " to ptr"));
                        recordRange value bounds;
                        cgPure value
                      }
               }
          else integerOperation p a b
      }
    };
  copyBytesReturn :: Map XName Scalar -> [] XName -> Build () -> Build ();
  copyBytesReturn scope names fallback =
    do {
      values <- L.mapM (numericBoxed scope) names;
      case values of {
        (:) source ((:) dest ((:) end ((:) offset ((:) index [])))) ->
          do {
            sourceView <- arrayView source;
            destView <- arrayView dest;
            bits <-
              L.mapM (\value -> result ("ptrtoint ptr " ++ (value ++ " to i64")))
                (args3 end offset index);
            tests <-
              L.mapM
                (\value ->
                   do {
                     low <- result ("and i64 " ++ (value ++ ", 1"));
                     result ("icmp ne i64 " ++ (low ++ ", 0"))
                   })
                bits;
            numbers <- L.mapM (\value -> result ("ashr i64 " ++ (value ++ ", 1"))) bits;
            case numbers of {
              (:) n ((:) o ((:) i [])) ->
                copyBytesChecks sourceView destView tests n o i fallback;
              _ -> failure "LLVM invalid copy indices"
            }
          };
        _ -> failure "LLVM invalid copy operands"
      }
    };
  copyBytesChecks :: (,) String String ->
                     (,) String String ->
                     [] String -> String -> String -> String -> Build () -> Build ();
  copyBytesChecks ((,) sourceLength sourceCells) ((,) destLength destCells) tests n o i fallback =
    do {
      validStart <- result ("icmp sge i64 " ++ (i ++ ", 0"));
      validEnd <- result ("icmp sge i64 " ++ (n ++ (", " ++ i)));
      validSource <- result ("icmp ule i64 " ++ (n ++ (", " ++ sourceLength)));
      validOffset <- result ("icmp ule i64 " ++ (o ++ (", " ++ destLength)));
      available <- result ("sub i64 " ++ (destLength ++ (", " ++ o)));
      validDest <- result ("icmp ule i64 " ++ (n ++ (", " ++ available)));
      count <- result ("sub i64 " ++ (n ++ (", " ++ i)));
      separate <- result ("icmp ne ptr " ++ (sourceCells ++ (", " ++ destCells)));
      samePosition <- result ("icmp eq i64 " ++ (o ++ ", 0"));
      disjoint <- result ("icmp uge i64 " ++ (o ++ (", " ++ count)));
      separateOrSame <- result ("or i1 " ++ (separate ++ (", " ++ samePosition)));
      safeAlias <- result ("or i1 " ++ (separateOrSame ++ (", " ++ disjoint)));
      let {
        validity =
          L.append tests
            (L.append (args3 validStart validEnd validSource)
               (args3 validOffset validDest safeAlias))
      };
      ready <- L.foldM (\a b -> result ("and i1 " ++ (a ++ (", " ++ b)))) "true" validity;
      fast <- fresh "copy.bulk.";
      slow <- fresh "copy.scalar.";
      emit ("  br i1 " ++ (ready ++ (", label %" ++ (fast ++ (", label %" ++ slow)))));
      label fast;
      from <- result ("getelementptr i8, ptr " ++ (sourceCells ++ (", i64 " ++ i)));
      start <- result ("add i64 " ++ (o ++ (", " ++ i)));
      to <- result ("getelementptr i8, ptr " ++ (destCells ++ (", i64 " ++ start)));
      emit
        ("  call void @llvm.memmove.p0.p0.i64(ptr " ++
         (to ++ (", ptr " ++ (from ++ (", i64 " ++ (count ++ ", i1 false)"))))));
      emit ("  ret ptr " ++ immediate 12);
      label slow;
      fallback
    }
}
