{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Main where

import Control.Lens
import Data.Text (Text, pack)
import Monomer

-- 1. 状态模型 (Model)
data AppModel = AppModel {
  _clickCount :: Int
} deriving (Eq, Show)

makeLenses ''AppModel

-- 2. 事件定义 (Event)
data AppEvent
  = AppInit
  | AppIncrease
  deriving (Eq, Show)  

-- 3. 视图渲染 (View)
buildUI
  :: WidgetEnv AppModel AppEvent
  -> AppModel
  -> WidgetNode AppModel AppEvent
buildUI wenv model = widgetTree where
  widgetTree = vstack
    [ label "我的 Galgame 管理系统"
        `styleBasic` [textSize 24, textCenter, paddingB 15]
    , label ("当前点击次数: " <> pack (show (model ^. clickCount)))
        `styleBasic` [textSize 16, textCenter,textUnderline, paddingB 20]
    , hstack
        [ filler
        , button "启动 / 测试点击" AppIncrease
            `styleBasic` [width 160, height 45, radius 8]
            `styleHover` [width 160, height 45, radius 8, bgColor (rgbHex "#FF9073")]
        , filler
        ]
    ] `styleBasic` [padding 40, bgColor (rgbHex "#1e1e1e")]

-- 4. 事件处理 (Update)
handleEvent
  :: WidgetEnv AppModel AppEvent
  -> WidgetNode AppModel AppEvent
  -> AppModel
  -> AppEvent
  -> [AppEventResponse AppModel AppEvent]
handleEvent wenv node model evt = case evt of
  AppInit     -> []
  AppIncrease -> [Model (model & clickCount +~ 1)]

config = [
  appWindowTitle "Gal Keeper",
  appTheme darkTheme,
  appFontDef "Regular" "C:/Windows/Fonts/msyh.ttc",
  appInitEvent AppInit
  ]  
-- 5. 程序入口 (直接读取 Windows 系统自带的微软雅黑字体)
main :: IO ()
main = do
  let initialModel = AppModel 0
  startApp initialModel handleEvent buildUI config