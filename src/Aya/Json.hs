-- | JSON 的公共设置。
module Aya.Json (
  fieldOptions,
  snakeOptions,
) where

import Data.Aeson (Options (..), camelTo2, defaultOptions)

-- | 字段名原样作键，缺省的 'Maybe' 字段可以省略。
fieldOptions :: Options
fieldOptions = defaultOptions{omitNothingFields = True}

-- | 字段名转成下划线风格，给模型看的结构用它。
snakeOptions :: Options
snakeOptions = defaultOptions{omitNothingFields = True, fieldLabelModifier = camelTo2 '_'}
