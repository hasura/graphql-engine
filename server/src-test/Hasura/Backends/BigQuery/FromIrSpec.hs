{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "avoid Language.GraphQL.Draft.Syntax.unsafeMkName" #-}

module Hasura.Backends.BigQuery.FromIrSpec (spec) where

import Control.Monad.Validate (runValidate)
import Data.Text qualified as T
import Hasura.Backends.BigQuery.FromIr
import Hasura.Backends.BigQuery.Instances.Types ()
import Hasura.Backends.BigQuery.ToQuery qualified as ToQuery
import Hasura.Backends.BigQuery.Types
import Hasura.Prelude
import Hasura.RQL.IR qualified as IR
import Hasura.RQL.Types.BackendType
import Hasura.RQL.Types.Column qualified as IR
import Hasura.RQL.Types.Common qualified as IR
import Hasura.RQL.Types.Schema.Options qualified as Options
import Language.GraphQL.Draft.Syntax qualified as G
import Test.Hspec

spec :: Spec
spec = describe "BigQuery distinct_on redaction" do
  it "partitions regular query rows by the redacted distinct expression" do
    sql <- translateRows regularSelect
    sql `shouldSatisfy` T.isInfixOf "PARTITION BY (CASE WHEN("
    sql `shouldSatisfy` T.isInfixOf "THEN `t_employee1`.`monthly_salary` ELSE NULL END)"
    sql `shouldSatisfy` (not . T.isInfixOf "PARTITION BY `t_employee1`.`monthly_salary`")

  it "partitions aggregate query rows by the redacted distinct expression" do
    sql <- translateAggregate aggregateSelect
    sql `shouldSatisfy` T.isInfixOf "PARTITION BY (CASE WHEN("
    sql `shouldSatisfy` T.isInfixOf "THEN `t_employee1`.`monthly_salary` ELSE NULL END)"
    sql `shouldSatisfy` (not . T.isInfixOf "PARTITION BY `t_employee1`.`monthly_salary`")

--------------------------------------------------------------------------------
-- Test helpers

idColumn :: IR.ColumnInfo 'BigQuery
idColumn = mkColumnInfo "id"

salaryColumn :: IR.ColumnInfo 'BigQuery
salaryColumn = mkColumnInfo "monthly_salary"

mkColumnInfo :: Text -> IR.ColumnInfo 'BigQuery
mkColumnInfo name =
  IR.ColumnInfo
    { ciColumn = ColumnName name,
      ciName = G.unsafeMkName name,
      ciPosition = 0,
      ciType = IR.ColumnScalar IntegerScalarType,
      ciIsNullable = False,
      ciDescription = Nothing,
      ciMutability = IR.ColumnMutability {_cmIsInsertable = False, _cmIsUpdatable = False}
    }

salaryRedaction :: IR.AnnRedactionExp 'BigQuery Expression
salaryRedaction =
  IR.RedactIfFalse
    ( IR.BoolField
        ( IR.AVColumn
            idColumn
            IR.NoRedaction
            [IR.AEQ IR.NonNullableComparison (int64Expr 3)]
        )
    )

distinctArgs :: IR.SelectArgsG 'BigQuery Expression
distinctArgs =
  IR.noSelectArgs
    { IR._saDistinct =
        Just
          ( IR.AnnDistinctColumn
              { IR._adcColumn = IR.ciColumn salaryColumn,
                IR._adcRedactionExpression = salaryRedaction
              }
              :| []
          ),
      IR._saOrderBy =
        Just
          ( orderBy salaryColumn salaryRedaction
              :| [orderBy idColumn IR.NoRedaction]
          )
    }

orderBy ::
  IR.ColumnInfo 'BigQuery ->
  IR.AnnRedactionExp 'BigQuery Expression ->
  IR.AnnotatedOrderByItemG 'BigQuery Expression
orderBy columnInfo redaction =
  IR.OrderByItemG
    { obiType = Just AscOrder,
      obiColumn = IR.AOCColumn columnInfo redaction,
      obiNulls = Nothing
    }

regularSelect :: IR.AnnSelectG 'BigQuery (IR.AnnFieldG 'BigQuery Void) Expression
regularSelect =
  IR.AnnSelectG
    { _asnFields =
        [ (IR.FieldName "id", IR.AFColumn (annColumn idColumn IR.NoRedaction)),
          (IR.FieldName "monthly_salary", IR.AFColumn (annColumn salaryColumn salaryRedaction))
        ],
      _asnFrom = IR.FromTable (TableName "employee" "hasura_test"),
      _asnPerm = IR.TablePerm IR.annBoolExpTrue Nothing,
      _asnArgs = distinctArgs,
      _asnStrfyNum = Options.Don'tStringifyNumbers,
      _asnNamingConvention = Nothing
    }

aggregateSelect :: IR.AnnSelectG 'BigQuery (IR.TableAggregateFieldG 'BigQuery Void) Expression
aggregateSelect =
  IR.AnnSelectG
    { _asnFields =
        [ ( IR.FieldName "aggregate",
            IR.TAFAgg [(IR.FieldName "count", IR.AFCount (CountType StarCountable))]
          )
        ],
      _asnFrom = IR.FromTable (TableName "employee" "hasura_test"),
      _asnPerm = IR.TablePerm IR.annBoolExpTrue Nothing,
      _asnArgs = distinctArgs,
      _asnStrfyNum = Options.Don'tStringifyNumbers,
      _asnNamingConvention = Nothing
    }

annColumn ::
  IR.ColumnInfo 'BigQuery ->
  IR.AnnRedactionExp 'BigQuery Expression ->
  IR.AnnColumnField 'BigQuery Expression
annColumn columnInfo redaction =
  IR.AnnColumnField
    { _acfColumn = IR.ciColumn columnInfo,
      _acfType = IR.ciType columnInfo,
      _acfAsText = False,
      _acfArguments = Nothing,
      _acfRedactionExpression = redaction
    }

translateRows ::
  IR.AnnSelectG 'BigQuery (IR.AnnFieldG 'BigQuery Void) Expression ->
  IO Text
translateRows annSelect =
  renderTranslation (mkSQLSelect IR.JASMultipleRows annSelect)

translateAggregate ::
  IR.AnnSelectG 'BigQuery (IR.TableAggregateFieldG 'BigQuery Void) Expression ->
  IO Text
translateAggregate annSelect =
  renderTranslation (fromSelectAggregate Nothing annSelect)

renderTranslation :: FromIr Select -> IO Text
renderTranslation translation =
  case runValidate (runFromIr defaultFromIrConfig translation) of
    Left errors -> expectationFailure' ("translation failed: " <> show errors)
    Right (select, _) -> pure (ToQuery.toTextFlat (ToQuery.fromSelect select))
  where
    expectationFailure' message = expectationFailure message >> error "unreachable"
