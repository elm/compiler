{-# LANGUAGE BangPatterns, ExtendedLiterals, MagicHash, QuasiQuotes, Rank2Types,
TemplateHaskell, UnboxedTuples
#-}
module Type.Type
  ( Constraint(..)
  , exists
  , Type(..)
  , (==>)
  , int, float, char, string, bool, never
  , vec2, vec3, vec4, mat4, texture
  --
  , module Type.Variable
  --
  , toAnnotation
  , toErrorType
  )
  where


import qualified Data.Map.Strict as Map
import qualified Data.Map.Utils as Map
import qualified Data.NonEmptyMap as NEM
import GHC.Exts (isTrue#)
import GHC.Int (Int(..))
import GHC.IO (IO(IO))
import GHC.Prim

import qualified Array as A
import qualified Crash
import qualified String as S

import qualified AST.Prim.Fields as F
import qualified AST.Prim.Name as N
import qualified AST.Prim.Operator as Op
import qualified AST.Prim.TypeIndex as T
import qualified AST.Prim.TypeMask as M
import qualified AST.Prim.TypeName as T
import qualified AST.Prim.TypeVar as T
import qualified Elm.Interface as I
import qualified Elm.ModuleName as ModuleName
import qualified Reporting.Annotation as A
import qualified Reporting.Error.Type as E
import qualified Reporting.Render.Type as Err
import qualified Type.UnionFind as UF
import Type.Variable



-- CONSTRAINTS


data Constraint
  = CTrue
  | CSaveTheEnvironment
  | CEqual A.Region E.Category Type (E.Expected Type)
  | CLocal A.Region N.Name (E.Expected Type)
  | CForeign A.Region N.Name I.Annotation (E.Expected Type)
  | COperator A.Region Op.Name I.Annotation (E.Expected Type)
  | CPattern A.Region E.PCategory Type (E.PExpected Type)
  | CAnd [Constraint]
  | CLet
      { _rigidVars :: [Variable]
      , _flexVars :: [Variable]
      , _header :: Map.Map N.Name (A.Located Type)
      , _headerCon :: Constraint
      , _bodyCon :: Constraint
      }


exists :: [Variable] -> Constraint -> Constraint
exists flexVars constraint =
  CLet [] flexVars Map.empty constraint CTrue



-- TYPES


data Type
  = VarN Variable
  | AppN ModuleName.Canonical T.Name M.Mask (A.Array Type)
  | FunN Type Type
  | TypeN (A.Array Variable) I.Type
  | EmptyN
  | UnitN
  | PairN Type Type
  | TripleN Type Type Type
  | RecordN F.Order# (NEM.Map N.Name Type)
  | ExtRecN F.Order# (NEM.Map N.Name Type) Type



-- FUNCTION TYPES


infixr 9 ==>


{-# INLINE (==>) #-}
(==>) :: Type -> Type -> Type
(==>) =
  FunN



-- PRIMITIVE TYPES


{-# NOINLINE int    #-}; int    :: Type; int    = AppN ModuleName.basics T.int    M.int    A.empty
{-# NOINLINE float  #-}; float  :: Type; float  = AppN ModuleName.basics T.float  M.float  A.empty
{-# NOINLINE char   #-}; char   :: Type; char   = AppN ModuleName.char   T.char   M.char   A.empty
{-# NOINLINE string #-}; string :: Type; string = AppN ModuleName.string T.string M.string A.empty
{-# NOINLINE bool   #-}; bool   :: Type; bool   = AppN ModuleName.basics T.bool   M.bool   A.empty
{-# NOINLINE never  #-}; never  :: Type; never  = AppN ModuleName.basics T.never  M.never  A.empty



-- WEBGL TYPES


{-# NOINLINE vec2    #-}; vec2    :: Type; vec2    = AppN ModuleName.vector2 T.vec2    M.vec2    A.empty
{-# NOINLINE vec3    #-}; vec3    :: Type; vec3    = AppN ModuleName.vector3 T.vec3    M.vec3    A.empty
{-# NOINLINE vec4    #-}; vec4    :: Type; vec4    = AppN ModuleName.vector4 T.vec4    M.vec4    A.empty
{-# NOINLINE mat4    #-}; mat4    :: Type; mat4    = AppN ModuleName.matrix4 T.mat4    M.mat4    A.empty
{-# NOINLINE texture #-}; texture :: Type; texture = AppN ModuleName.texture T.texture M.texture A.empty



-- TO TYPE ANNOTATION


toAnnotation :: Variable -> IO I.Annotation
toAnnotation variable =
  do  registry <- toRegistry variable
      I.Forall (T.toArray registry) <$> variableToType registry variable


variableToType :: T.Registry -> Variable -> IO I.Type
variableToType registry =
    go
  where
    go variable =
      do  (Descriptor content _ _ _) <- UF.get variable
          case content of
            Structure        t -> goStructure t
            Flex             v -> pure $ I.TVar $ T.lookup v registry
            Rigid            v -> pure $ I.TVar $ T.lookup v registry
            Alias h n m xs t _ -> goAlias h n m xs t
            Error              -> $(Crash.crash 'variableToType) "cannot handle Error types"

    goAlias h n m xs t =
      do  args <- A.traverseIO go xs
          pure $ I.TAlias h n m args t

    goStructure term =
      case term of
        Fun1 a b       -> goFunction <$> go a <*> go b
        App1 h n m xs  -> I.TType h n m <$> A.traverseIO go xs
        Unit1          -> pure I.TUnit
        Empty1         -> pure I.TEmpty
        Pair1   a b    -> I.TPair   <$> go a <*> go b
        Triple1 a b c  -> I.TTriple <$> go a <*> go b <*> go c
        Record1 o fs   -> I.TRecord . F.Fields o <$> NEM.traverse go fs
        ExtRec1 o fs e -> goExtRec  . F.Fields o <$> NEM.traverse go fs <*> go e

    goFunction a b =
      case b of
        I.TLambda x y zs   -> I.TLambda a x (y:zs)
        I.TVar _           -> I.TLambda a b []
        I.TType  _ _ _ _   -> I.TLambda a b []
        I.TAlias _ _ _ _ _ -> I.TLambda a b []
        I.TUnit            -> I.TLambda a b []
        I.TPair _ _        -> I.TLambda a b []
        I.TTriple _ _ _    -> I.TLambda a b []
        I.TEmpty           -> I.TLambda a b []
        I.TRecord _        -> I.TLambda a b []
        I.TExtRec _ _      -> I.TLambda a b []

    goExtRec fields ext =
      case ext of
        I.TEmpty            -> I.TRecord fields
        I.TRecord fs        -> I.TRecord (F.extend fields fs)
        I.TExtRec fs i      -> I.TExtRec (F.extend fields fs) i
        I.TVar i            -> I.TExtRec fields i
        I.TAlias _ _ _ xs t -> goExtRec fields (I.dealias xs t)
        I.TType _ _ _ _     -> $(Crash.crash 'variableToType) "ran into invalid record extension (Custom Type)"
        I.TLambda _ _ _     -> $(Crash.crash 'variableToType) "ran into invalid record extension (Lambda)"
        I.TUnit             -> $(Crash.crash 'variableToType) "ran into invalid record extension (Unit)"
        I.TPair _ _         -> $(Crash.crash 'variableToType) "ran into invalid record extension (Pair)"
        I.TTriple _ _ _     -> $(Crash.crash 'variableToType) "ran into invalid record extension (Triple)"



-- TO ERROR TYPE


toErrorType :: Variable -> IO Err.Type
toErrorType variable =
  do  _ <- toRegistry variable
      variableToErrorType variable


variableToErrorType :: Variable -> IO Err.Type
variableToErrorType =
    go
  where
    go variable =
      do  (Descriptor content rank mark copy) <- UF.get variable
          if mark == occursMark
            then pure Err.Infinite
            else
              do  UF.set variable (Descriptor content rank occursMark copy)
                  errType <- goContent content
                  UF.modify variable (\desc -> desc { _mark = mark })
                  pure errType

    goContent content =
      case content of
        Structure        t -> goStructure t
        Flex             v -> pure $ Err.Flex  v
        Rigid            v -> pure $ Err.Rigid v
        Alias h n m xs _ v -> goAlias h n m xs v
        Error              -> pure Err.Error

    goAlias h n m xs v =
      do  xs' <- A.traverseIO go xs
          t   <- go v
          pure $ Err.Alias h n m (A.toList xs') t

    goStructure t =
      case t of
        App1 h n m xs  -> Err.Type h n m . A.toList <$> A.traverseIO go xs
        Fun1 a b       -> goFunction <$> go a <*> go b
        Unit1          -> return Err.Unit
        Pair1   a b    -> Err.Pair   <$> go a <*> go b
        Triple1 a b c  -> Err.Triple <$> go a <*> go b <*> go c
        Empty1         -> return Err.Empty
        Record1 o fs   -> Err.Record . F.Fields o <$> NEM.traverse go fs
        ExtRec1 o fs e -> goExtRec . F.Fields o <$> NEM.traverse go fs <*> go e

    goFunction a b =
      case b of
        Err.Lambda x y zs   -> Err.Lambda a x (y:zs)
        Err.Flex _          -> Err.Lambda a b []
        Err.Rigid _         -> Err.Lambda a b []
        Err.Error           -> Err.Lambda a b []
        Err.Infinite        -> Err.Lambda a b []
        Err.Type _ _ _ _    -> Err.Lambda a b []
        Err.Alias _ _ _ _ _ -> Err.Lambda a b []
        Err.Unit            -> Err.Lambda a b []
        Err.Pair _ _        -> Err.Lambda a b []
        Err.Triple _ _ _    -> Err.Lambda a b []
        Err.Empty           -> Err.Lambda a b []
        Err.Record _        -> Err.Lambda a b []
        Err.ExtRec _ _      -> Err.Lambda a b []

    goExtRec fields ext =
      case ext of
        Err.Empty           -> Err.Record fields
        Err.Record fs       -> Err.Record (F.extend fields fs)
        Err.ExtRec fs e     -> Err.ExtRec (F.extend fields fs) e
        Err.Flex  v         -> Err.ExtRec fields (Err.ExtFlex  v)
        Err.Rigid v         -> Err.ExtRec fields (Err.ExtRigid v)
        Err.Alias _ _ _ _ t -> goExtRec fields t
        Err.Error           -> Err.Error
        Err.Infinite        -> Err.Infinite
        Err.Lambda _ _ _    -> $(Crash.crash 'variableToErrorType) "ran into invalid record extension (Lambda)"
        Err.Type _ _ _ _    -> $(Crash.crash 'variableToErrorType) "ran into invalid record extension (Type)"
        Err.Unit            -> $(Crash.crash 'variableToErrorType) "ran into invalid record extension (Unit)"
        Err.Pair _ _        -> $(Crash.crash 'variableToErrorType) "ran into invalid record extension (Pair)"
        Err.Triple _ _ _    -> $(Crash.crash 'variableToErrorType) "ran into invalid record extension (Triple)"



--------------------------------------------------------------------------------
-- TYPE VARIABLE NAMES ---------------------------------------------------------
--------------------------------------------------------------------------------


-- TO REGISTRY
--
-- Gather all of the type variable names within the type. If there is name overlap,
-- add an index to the later names and mutate the underlying type.
--
-- Unnamed variables are assigned unique names at the end to ensure that user
-- suggestions take precedence.


toRegistry :: Variable -> IO T.Registry
toRegistry variable0 =
  case gatherNames variable0 of
    Namer k ->
      k Map.empty Map.empty $ \named unnamed () ->
        do  state <- initState 5#
            T.fromDict <$> Map.foldlWithKeyM (add state) named unnamed
  where
    add state (T.Var _ con) (Unnamed variable) named =
      case con of
        T.Any        -> go 0# T.genAny
        T.Comparable -> go 1# T.genComparable
        T.Appendable -> go 2# T.genAppendable
        T.CompAppend -> go 3# T.genCompAppend
        T.Number     -> go 4# T.genNumber
      where
        go offset gen =
          do  var <- incrState offset state gen
              if Map.member var named
                then go offset gen
                else
                  do  UF.modify variable (\desc -> desc { _content = Flex var })
                      return $ Map.insert var (Named variable) named



-- NAME STATE


data NameState =
  NameState (MutableByteArray# RealWorld)


initState :: Int# -> IO NameState
initState len =
  IO $ \s0 ->
    case newByteArray# len           s0 of { (# s1, mba #) ->
    case setByteArray# mba 0# len 0# s1 of {    s2         ->
      (# s2, NameState mba #)
    }}


incrState :: Int# -> NameState -> (Int -> a) -> IO a
incrState offset (NameState mba) mk =
  IO $ \s0 ->
    case readWord8Array#  mba offset                        s0 of { (# s1, w #) ->
    case writeWord8Array# mba offset (plusWord8# w 1#Word8) s1 of {    s2       ->
      (# s2, mk (I# (word2Int# (word8ToWord# w))) #)
    }}



-- GATHER NAMES
--
-- Gather all type variable names. Rigid variables will have names, but some
-- flex variables may not. Collect unnamed flex variables so that they can be
-- assigned names at the end, avoiding clashes with rigid names.


newtype Namer a =
  Namer (forall r. Map.Map T.Var Named -> Map.Map T.Var Unnamed -> (Map.Map T.Var Named -> Map.Map T.Var Unnamed -> a -> IO r) -> IO r)


newtype Named   = Named   Variable
newtype Unnamed = Unnamed Variable


gatherNames :: Variable -> Namer ()
gatherNames =
    go
  where
    go variable =
      do  (Descriptor content rank mark copy) <- io $ UF.get variable
          if mark == occursMark
            then pure ()
            else
            do  io $ UF.set variable (Descriptor content rank occursMark copy)
                goContent variable content
                io $ UF.modify variable (\desc -> desc { _mark = mark })

    goContent variable content =
      case content of
        Error              -> pure ()
        Flex             x -> goFlex  x variable
        Rigid            x -> goRigid x variable
        Alias _ _ _ xs _ _ -> A.traverse_ go xs
        Structure t ->
          case t of
            App1 _ _ _ xs  -> A.traverse_ go xs
            Fun1 x y       -> go x *> go y
            Unit1          -> pure ()
            Pair1   a b    -> go a *> go b
            Triple1 a b c  -> go a *> go b *> go c
            Empty1         -> pure ()
            Record1 _ fs   -> NEM.traverse_ go fs
            ExtRec1 _ fs e -> go e *> NEM.traverse_ go fs

    goRigid var variable =
      Namer $ \named unnamed cont ->
        case Map.lookup var named of
          Nothing ->
            cont (Map.insert var (Named variable) named) unnamed ()

          Just (Named variable') ->
            do  same <- UF.equivalent variable variable'
                if same
                  then cont named unnamed ()
                  else
                    do  newNamed <- addOverlap var Rigid Named variable named
                        cont newNamed unnamed ()

    goFlex var@(T.Var name con) variable =
      Namer $ \named unnamed cont ->
        if S.isEmpty name
        then
          do  let unnamedVar = T.Var (T.genIndexed hash (Map.size unnamed)) con
              UF.modify variable (\desc -> desc { _content = Flex unnamedVar })
              cont named (Map.insert unnamedVar (Unnamed variable) unnamed) ()
        else
          if isUnknown name
          then
            case Map.lookup var unnamed of
              Nothing ->
                cont named (Map.insert var (Unnamed variable) unnamed) ()

              Just (Unnamed variable') ->
                do  same <- UF.equivalent variable variable'
                    if same
                      then cont named unnamed ()
                      else
                        do  newUnnamed <- addOverlap var Flex Unnamed variable unnamed
                            cont named newUnnamed ()
          else
            case Map.lookup var named of
              Nothing ->
                cont (Map.insert var (Named variable) named) unnamed ()

              Just (Named variable') ->
                do  same <- UF.equivalent variable variable'
                    if same
                      then cont named unnamed ()
                      else
                        do  newNamed <- addOverlap var Flex Named variable named
                            cont newNamed unnamed ()

    isUnknown (S.String ba) =
      isTrue# (indexWord8Array# ba 0# `eqWord8#` 0x23#Word8 {- # -})

    addOverlap (T.Var name con) mkContent mkValue variable dict =
        loop 1
      where
        loop i =
          do  let var = T.Var (T.genIndexed name i) con
              case Map.lookup var dict of
                Just _  -> loop (i + 1)
                Nothing ->
                  do  UF.modify variable (\desc -> desc { _content = mkContent var })
                      pure $ Map.insert var (mkValue variable) dict


hash :: S.String
hash =
  [S.ascii|#|]


io :: IO a -> Namer a
io work =
  Namer $ \n u cont ->
    cont n u =<< work


instance Functor Namer where
  {-# INLINE fmap #-}
  fmap func (Namer k) =
    Namer $ \named unnamed cont -> k named unnamed (\n u a -> cont n u (func a))


instance Applicative Namer where
  {-# INLINE pure #-}
  pure a =
    Namer $ \n u cont -> cont n u a

  {-# INLINE (<*>) #-}
  (<*>) (Namer kF) (Namer kA) =
    Namer $ \n0 u0 cont ->
      kF n0 u0 $ \n1 u1 f ->
      kA n1 u1 $ \n2 u2 a -> cont n2 u2 (f a)

  {-# INLINE (*>) #-}
  (*>) (Namer kA) (Namer kB) =
    Namer $ \named unnamed cont ->
      kA named unnamed $ \n u _ -> kB n u cont


instance Monad Namer where
  {-# INLINE (>>=) #-}
  (>>=) (Namer kA) callback =
    Namer $ \named unnamed cont ->
      kA named unnamed $ \n u a -> case callback a of { Namer kB -> kB n u cont }


