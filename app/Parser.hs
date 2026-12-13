module Parser (asum, module Parser) where

import Control.Applicative
import Control.Monad
import Control.Monad.Loops
import Data.Either
import Data.Functor
import Data.String (IsString (fromString))
import Data.Text
import Data.Text.Read as TR
import Effectful
import Effectful.Error.Static
import Effectful.State.Static.Local
import Prelude hiding (drop, length, null, takeWhile, (*>), (<*))
import Prelude qualified as P

-- My own parsing library designed around splitting text into subparts that are
-- parsed independently. I find this more intuitive than the normal parser
-- combinators.

infixl 5 <*, *>

(*>) :: (Applicative f) => f a -> f b -> f b
(*>) = (P.*>)

(<*) :: (Applicative f) => f a -> f b -> f a
(<*) = (P.<*)

parseText :: Parser a -> Text -> a
parseText (Parser parser) t =
  runPureEff
    $ runErrorNoCallStackWith (error . unpack)
    $ evalState (ParserState t) parser

isComplete :: ParserState -> Bool
isComplete (ParserState remaining) = null remaining

data ParserState = ParserState {readState :: Text}

newtype Parser a = Parser (Eff [State ParserState, Error Text] a)
  deriving (Functor, Applicative, Monad)

instance Alternative Parser where
  lhs <|> rhs =
    trying lhs >>= \case
      Left _ -> rhs
      Right a -> pure a
  empty = failParser "Empty Alternative"

instance MonadPlus Parser

instance (a ~ ()) => IsString (Parser a) where
  fromString = expect . pack

expect :: Text -> Parser ()
expect t = Parser do
  ParserState input <- get
  unless (t `isPrefixOf` input) do throwError_ $ "Expected " <> t <> " but got " <> input
  modify (ParserState . drop (length t) . readState)

peekRest :: Parser Text
peekRest = Parser $ gets readState

putRest :: Text -> Parser ()
putRest = Parser . put . ParserState

withText :: Parser a -> Text -> Parser (a, ParserState)
withText (Parser inner) input = Parser do
  raise $ runState (ParserState input) inner

failParser :: Text -> Parser a
failParser = Parser . throwError

eof :: Parser Bool
eof = fmap null peekRest

hasMore :: Parser Bool
hasMore = fmap not eof

int :: Parser Int
int = fromReader (TR.signed TR.decimal)

double :: Parser Double
double = fromReader (TR.signed TR.double)

fromReader :: TR.Reader a -> Parser a
fromReader reader = do
  input <- peekRest
  case reader input of
    Left e -> failParser $ pack e <> " parsing: " <> input
    Right (a, rest) -> putRest rest $> a

parseTo :: Text -> Parser a -> Parser a
parseTo breakPoint inner = do
  input <- peekRest
  let (inside, rest) = breakOn breakPoint input
  (a, unused) <- inner `withText` inside
  unless (isComplete unused) do failParser $ "Expected " <> breakPoint <> " but found " <> readState unused
  putRest rest
  unless (null rest) $ expect breakPoint
  pure a

takeRest :: Parser Text
takeRest = do
  rest <- peekRest
  putRest "" $> rest

upTo :: Text -> Parser Text
upTo to = parseTo to takeRest

lineOf :: Parser a -> Parser a
lineOf = parseTo "\n"

linesOf :: Parser a -> Parser [a]
linesOf inner = untilM (lineOf inner) eof

sepBy :: Parser a -> Text -> Parser [a]
sepBy inner sep = untilM (parseTo sep inner) eof

peek :: Parser (Maybe Char)
peek = Parser $ gets $ fmap fst . uncons . readState

trying :: Parser a -> Parser (Either Text a)
trying (Parser p) = Parser do
  initial <- get @ParserState
  result <- withoutCallstack <$> tryError p
  when (isLeft result) do put initial
  pure result
 where
  withoutCallstack (Left (_, e)) = Left e
  withoutCallstack (Right a) = Right a
