{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which parameters a part of an agent template can depend on, for certain.

Evaluating a template with a few values shows that a parameter matters, never
that it does not: @branch($a, eq($ctx.x, "open sesame"), $b)@ gives the same
for every value one would try. So the program is run here with each open
parameter standing for every value it can have. What comes out is either a
value, which is then the same whatever the parameters are, or the set of the
parameters it may be computed from.

The answer errs on one side only: a parameter that is not named has no
influence, for all values the template evaluates with; one that is named may
have none. What this does not follow (a document, a function chosen by a
value) is an error, 'Unsure', and then nothing is said.

Where a template fails for some values there is no agent, so nothing has to
be said about them.
-}
module System.Agents.FileLoader.TemplateDepends (
    Params,
    Part,
    Unsure (..),
    templateParts,
    partAt,
    partItems,
    partParams,
    partValue,
) where

import Control.Monad (foldM, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (fromFloatDigits, toRealFloat)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import Tramaj.Ast (Expr (..), ParamValue (..), Program (..), Stmt (..))
import qualified Tramaj.Ast as Tramaj.Ast
import qualified Tramaj.Eval as Tramaj

import System.Agents.Tools.Params.Types (ParamName)

-- | The parameters something may be computed from.
type Params = Set ParamName

-- | Why nothing can be said.
newtype Unsure = Unsure Text
    deriving (Show, Eq)

{- | A value of the program, for all values of the open parameters at once. A
value with no 'Any' and no 'Maybe' field in it is the same for all of them.
-}
data Part
    = -- | Null, a boolean, a number or a string.
      Scalar Aeson.Value
    | Items [Part]
    | Fields (Map Text Field)
    | -- | Some JSON value computed from these parameters and no other.
      Any Params
    | Function [Text] Expr Env
    | Builtin Text
    | -- | An import that was not read yet: a library and its parameters.
      Library Text (Map Text Part)
    | -- | What is only good for being passed on: a constraint, a document.
      Opaque Text

-- | A field: 'Just' the parameters that decide whether it is there.
data Field = Field (Maybe Params) Part

type Env = Map Text Part

-------------------------------------------------------------------------------
-- What came out
-------------------------------------------------------------------------------

-- | A field of an object, by name: null when it is never there.
partAt :: Text -> Part -> Either Unsure Part
partAt name = \case
    Fields o -> case Map.lookup name o of
        Nothing -> Right (Scalar Aeson.Null)
        Just (Field Nothing v) -> Right v
        Just (Field (Just p) v) -> Any . (p <>) <$> partParams v
    Any p -> Right (Any p)
    Scalar _ -> Right (Scalar Aeson.Null)
    _ -> Left (Unsure ("no fields to read " <> name <> " from"))

-- | The items of an array, or the parameters it is computed from.
partItems :: Part -> Either Params [Part]
partItems = \case
    Items xs -> Right xs
    Any p -> Left p
    _ -> Right []

-- | The parameters a value may be computed from: none when it is always the same.
partParams :: Part -> Either Unsure Params
partParams = \case
    Scalar _ -> Right Set.empty
    Any p -> Right p
    Items xs -> mconcat <$> mapM partParams xs
    Fields o -> mconcat <$> mapM (\(Field p v) -> (maybe mempty id p <>) <$> partParams v) (Map.elems o)
    Function{} -> notJson "a function"
    Builtin n -> notJson n
    Library n _ -> notJson ("the import of " <> n)
    Opaque what -> notJson what
  where
    notJson what = Left (Unsure (what <> " where a value is expected"))

-- | The value, when it is always the same.
partValue :: Part -> Maybe Aeson.Value
partValue = \case
    Scalar v -> Just v
    Items xs -> Aeson.Array . Vector.fromList <$> mapM partValue xs
    Fields o -> Aeson.Object . KeyMap.fromList <$> mapM fixed (Map.toList o)
    _ -> Nothing
  where
    fixed (k, Field Nothing v) = (,) (Key.fromText k) <$> partValue v
    fixed _ = Nothing

-------------------------------------------------------------------------------
-- Running the program
-------------------------------------------------------------------------------

{- | The value of a template, where the context has these values and every
other name that is read in it is open.
-}
templateParts :: Map Text Program -> Map ParamName Aeson.Value -> Program -> Either Unsure Part
templateParts libraries given program =
    fst <$> runRun (eval libraries Set.empty (startEnv (Fields context)) (Tramaj.Ast.programRoot program)) fuel
  where
    context = Map.union (Map.map (Field Nothing . fromJson) given) (Map.fromList [(n, Field Nothing (Any (Set.singleton n))) | n <- names (Tramaj.Ast.programRoot program)])
    names e =
        [n | Path "ctx" (n : _) <- [e]]
            <> [n | Demand (n : _) <- [e]]
            <> [n | Import _ params <- [e], (_, PFromContext (n : _)) <- params]
            <> concatMap names (Tramaj.Ast.subExprs e)

-- | More than any agent file takes, and a fraction of a second.
fuel :: Int
fuel = 300000

newtype Run a = Run {runRun :: Int -> Either Unsure (a, Int)}

instance Functor Run where
    fmap f (Run r) = Run $ \n -> case r n of
        Left why -> Left why
        Right (a, n') -> Right (f a, n')

instance Applicative Run where
    pure a = Run $ \n -> Right (a, n)
    Run f <*> Run a = Run $ \n -> do
        (g, n') <- f n
        (x, n'') <- a n'
        pure (g x, n'')

instance Monad Run where
    Run a >>= f = Run $ \n -> a n >>= \(x, n') -> runRun (f x) n'

unsure :: Text -> Run a
unsure = Run . const . Left . Unsure

lifted :: Either Unsure a -> Run a
lifted r = Run $ \n -> (\a -> (a, n)) <$> r

tick :: Run ()
tick = Run $ \n -> if n <= 0 then Left (Unsure "the template takes too long to follow") else Right ((), n - 1)

startEnv :: Part -> Env
startEnv ctx = Map.insert "ctx" ctx (Map.fromList [(n, Builtin n) | n <- Tramaj.builtinNames])

fromJson :: Aeson.Value -> Part
fromJson = \case
    Aeson.Array xs -> Items (map fromJson (toList xs))
    Aeson.Object o -> Fields (Map.fromList [(Key.toText k, Field Nothing (fromJson v)) | (k, v) <- KeyMap.toList o])
    v -> Scalar v

eval :: Map Text Program -> Set Text -> Env -> Expr -> Run Part
eval libraries entered = go
  where
    go :: Env -> Expr -> Run Part
    go env expr =
        tick >> case expr of
            Path root fields -> maybe (unsure ("no binding " <> root)) (`walk` fields) (Map.lookup root env)
            FieldAccess target fields -> go env target >>= (`walk` fields)
            Call fn args -> do
                f <- go env fn
                mapM (go env) args >>= apply f
            Lambda params body -> pure (Function params body env)
            Let name value body -> go env value >>= \v -> go (Map.insert name v env) body
            TypeAnnotate name _ value body -> go env (Let name value body)
            StringLit s -> pure (Scalar (Aeson.String s))
            NumberLit n -> pure (Scalar (Aeson.Number (fromFloatDigits n)))
            BoolLit b -> pure (Scalar (Aeson.Bool b))
            NullLit -> pure (Scalar Aeson.Null)
            ArrayLit xs -> Items <$> mapM (go env) xs
            ObjectLit entries -> Fields . Map.fromList <$> mapM (\(k, e) -> (\v -> (k, Field Nothing v)) <$> go env e) entries
            Branch cond yes no ->
                go env cond >>= \case
                    Scalar (Aeson.Bool b) -> go env (if b then yes else no)
                    Any p -> do
                        a <- go env yes
                        b <- go env no
                        joined p a b
                    _ -> unsure "a condition that is no boolean"
            Map coll fn -> do
                items <- go env coll
                f <- go env fn
                case items of
                    Items xs -> Items <$> mapM (apply f . pure) xs
                    Any p -> do
                        made <- apply f [Any p] >>= flat
                        pure (Any (p <> made))
                    _ -> unsure "map over something that is no array"
            Filter coll fn -> do
                items <- go env coll
                f <- go env fn
                case items of
                    Items xs -> do
                        kept <- mapM (apply f . pure) xs
                        case mapM (\case Scalar (Aeson.Bool b) -> Just b; _ -> Nothing) kept of
                            Just known -> pure (Items [x | (x, True) <- zip xs known])
                            Nothing -> Any . mconcat <$> mapM flat (xs <> kept)
                    Any p -> do
                        kept <- apply f [Any p] >>= flat
                        pure (Any (p <> kept))
                    _ -> unsure "filter over something that is no array"
            Scan coll start fn -> steps env coll start fn $ \accs -> pure (Items accs)
            Fold coll start fn -> steps env coll start fn (pure . last)
            Concat a b -> do
                l <- go env a
                r <- go env b
                case (l, r) of
                    (Scalar (Aeson.String x), Scalar (Aeson.String y)) -> pure (Scalar (Aeson.String (x <> y)))
                    (Items x, Items y) -> pure (Items (x <> y))
                    (Fields x, Fields y) -> do
                        both <- sequence (Map.intersectionWith over x y)
                        pure (Fields (Map.unions [both, y, x]))
                    _ -> (\p q -> Any (p <> q)) <$> flat l <*> flat r
            Import name params -> Library name . Map.fromList . concat <$> mapM param params
              where
                param (k, PExpr e) = (\v -> [(k, v)]) <$> go env e
                param (k, PFromContext path) = (\v -> [(k, v)]) <$> go env (Path "ctx" path)
                param (_, PType _) = pure []
            -- What is emitted never changes the value.
            Emit _ body -> go env body
            TypeDecl _ _ body -> go env body
            TypeEmit _ _ body -> go env body
            Constrain _ _ -> pure (Opaque "a constraint")
            Demand path -> go env (Path "ctx" path)
            Element{} -> pure (Opaque "a document")
            Fragment _ -> pure (Opaque "a document")
            AdaptActions{} -> pure (Opaque "a document")
            Alloc _ _ -> unsure "a symbol"

    -- The right one wins where it is there.
    over :: Field -> Field -> Run Field
    over (Field inLeft l) (Field inRight r) = case inRight of
        Nothing -> pure (Field Nothing r)
        Just p -> Field ((p <>) <$> inLeft) <$> joined p l r

    steps :: Env -> Expr -> Expr -> Expr -> ([Part] -> Run Part) -> Run Part
    steps env coll start fn done = do
        items <- go env coll
        acc0 <- go env start
        f <- go env fn
        case items of
            Items xs -> foldM (\accs x -> (\next -> accs <> [next]) <$> apply f [last accs, x]) [acc0] xs >>= done
            Any p -> Any <$> (((p <>) <$> flat acc0) >>= settle p f)
            _ -> unsure "a fold over something that is no array"

    -- Any number of steps over unknown items: until nothing is added.
    settle :: Params -> Part -> Params -> Run Params
    settle p f acc = do
        next <- (acc <>) <$> (apply f [Any acc, Any p] >>= flat)
        if next == acc then pure acc else settle p f next

    walk :: Part -> [Text] -> Run Part
    walk v [] = pure v
    walk v fields@(name : rest) = case v of
        -- Where the field is not there, the template fails.
        Fields o -> maybe (unsure ("no field " <> name)) (\(Field _ x) -> walk x rest) (Map.lookup name o)
        Any p -> pure (Any p)
        Library lib params -> load lib params fields
        _ -> unsure ("no fields to read " <> name <> " from")

    load :: Text -> Map Text Part -> [Text] -> Run Part
    load lib params fields = do
        when (Set.member lib entered) $ unsure ("the library " <> lib <> " imports itself")
        program <- maybe (unsure ("no library " <> lib)) pure (Map.lookup lib libraries)
        let (statements, root) = Tramaj.Ast.unlets (Tramaj.Ast.programRoot program)
            inside = eval libraries (Set.insert lib entered)
            bind (env, bound) stmt =
                tick >> case stmt of
                    SLet n e -> binding n e
                    SAnnotate n _ e -> binding n e
                    _ -> pure (env, bound)
              where
                binding n e = (\v -> (Map.insert n v env, if Tramaj.Ast.isHiddenName n then bound else Map.insert n v bound)) <$> inside env e
        (env, bound) <- foldM bind (startEnv (Fields (Map.map (Field Nothing) params)), Map.empty) statements
        case fields of
            "vals" : rest -> walk (Fields (Map.map (Field Nothing) bound)) rest
            "rendered" : rest -> inside env root >>= (`walk` rest)
            _ -> unsure ("no such part of the library " <> lib)

    apply :: Part -> [Part] -> Run Part
    apply f args = case f of
        Function params body env
            | length params == length args -> go (Map.union (Map.fromList (zip params args)) env) body
            | otherwise -> unsure "a call with a wrong number of arguments"
        Builtin name -> builtin name args
        Library lib params
            | [Fields more] <- args, all present more -> pure (Library lib (Map.union (Map.map (\(Field _ v) -> v) more) params))
        _ -> unsure "a call of something that is no function"
      where
        present (Field p _) = maybe True (const False) p

    flat :: Part -> Run Params
    flat = lifted . partParams

    -- One of two values, as these parameters decide.
    joined :: Params -> Part -> Part -> Run Part
    joined p a b = case (a, b) of
        (Scalar x, Scalar y) | x == y -> pure a
        (Builtin x, Builtin y) | x == y -> pure a
        (Items xs, Items ys) | length xs == length ys -> Items <$> sequence (zipWith (joined p) xs ys)
        (Fields x, Fields y) -> do
            both <- sequence (Map.intersectionWith (\(Field s v) (Field t w) -> Field (if s == Nothing && t == Nothing then Nothing else Just (p <> maybe mempty id s <> maybe mempty id t)) <$> joined p v w) x y)
            let only = Map.map (\(Field s v) -> Field (Just (maybe p (p <>) s)) v)
            pure (Fields (Map.unions [both, only (Map.difference x y), only (Map.difference y x)]))
        _ -> (\q r -> Any (p <> q <> r)) <$> flat a <*> flat b

    builtin :: Text -> [Part] -> Run Part
    builtin name args = case (name, args) of
        ("has", [Fields o, Scalar key]) -> case key of
            Aeson.String k -> pure $ case Map.lookup k o of
                Nothing -> bool False
                Just (Field Nothing _) -> bool True
                Just (Field (Just p) _) -> Any p
            _ -> pure (bool False)
        ("has", [Items xs, Scalar key]) -> pure (bool (maybe False (const True) (item xs key)))
        ("lookup", [Fields o, Scalar key, other]) -> case key of
            Aeson.String k -> case Map.lookup k o of
                Nothing -> pure other
                Just (Field Nothing v) -> pure v
                Just (Field (Just p) v) -> joined p v other
            _ -> pure other
        ("lookup", [Items xs, Scalar key, other]) -> pure (maybe other id (item xs key))
        ("lookup", [Fields o, Any p, other]) -> foldM (\acc (Field s v) -> joined (maybe p (p <>) s) acc v) other (Map.elems o)
        ("lookup", [Items xs, Any p, other]) -> foldM (joined p) other xs
        ("lookup", [Scalar _, _, other]) -> pure other
        ("concat", _) | Just lists <- mapM known args -> pure (Items (concat lists))
        ("append", [Items xs, x]) -> pure (Items (xs <> [x]))
        (_, [Items xs]) | name `elem` ["cardinality", "count"] -> pure (Scalar (Aeson.Number (fromIntegral (length xs))))
        _
            | name `notElem` Tramaj.builtinNames -> unsure ("no function " <> name)
            -- Nothing unknown: what the language itself says.
            | Just values <- mapM partValue args -> case Tramaj.evalProgram Tramaj.Concrete Map.empty (argument values) (ExpressionProgram (Call (Path name []) [Path "ctx" [argName i] | i <- [1 .. length args]])) of
                Right (Tramaj.OValue v) -> pure (fromJson v)
                _ -> unsure (name <> " does not take these arguments")
            | otherwise -> Any . mconcat <$> mapM flat args
      where
        known = \case
            Items xs -> Just xs
            _ -> Nothing
        argument values = Aeson.object [(Key.fromText (argName i), v) | (i, v) <- zip [1 ..] values]
        argName :: Int -> Text
        argName i = "a" <> Text.pack (show i)
        bool = Scalar . Aeson.Bool

    item :: [Part] -> Aeson.Value -> Maybe Part
    item xs = \case
        Aeson.Number n
            | let d = toRealFloat n :: Double
                  i = round d :: Int
            , fromIntegral i == d
            , i >= 0
            , x : _ <- drop i xs ->
                Just x
        _ -> Nothing
