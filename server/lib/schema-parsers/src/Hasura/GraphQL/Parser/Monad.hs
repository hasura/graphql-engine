-- | The monad in which GraphQL queries are parsed.
module Hasura.GraphQL.Parser.Monad
  ( Parse,
    runParse,
    ParseError (..),
    withKey,
    withPath,
    parseErrorWith,
    parseError,
  )
where

import Control.Monad.Except
import Data.Aeson (JSONPath)
import Data.Aeson.Types qualified as J
import Data.Functor.Identity
import Hasura.Base.ErrorMessage
import Hasura.GraphQL.Parser.ErrorCode
import Prelude

-- -------------------------------------------------------------------------------------------------
-- query parsing

-- | The monad that all parsers (FieldParser, InputFieldsParser, Directive,
-- etc) run in.
newtype Parse a = Parse
  { unParse :: Except ParseError a
  }
  deriving newtype (Functor, Applicative, Monad)

runParse ::
  (MonadError ParseError m) =>
  Parse a ->
  m a
runParse parse =
  either throwError pure . runExcept $ unParse parse

-- | Run a parser with an extra element added to the front of the path of any
-- parse error it raises.
withKey :: J.JSONPathElement -> Parse a -> Parse a
withKey key = Parse . withExceptT (\pe -> pe {pePath = key : pePath pe}) . unParse

withPath :: J.JSONPath -> Parse a -> Parse a
withPath path action = foldr withKey action path

-- | Raise a parse error. Parse errors cannot be caught.
parseErrorWith :: ParseErrorCode -> ErrorMessage -> Parse a
parseErrorWith code message = Parse $ do
  throwError $ ParseError {peCode = code, pePath = [], peMessage = message}

parseError :: ErrorMessage -> Parse a
parseError = parseErrorWith ValidationFailed

data ParseError = ParseError
  { pePath :: JSONPath,
    peMessage :: ErrorMessage,
    peCode :: ParseErrorCode
  }
