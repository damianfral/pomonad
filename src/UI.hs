{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoImplicitPrelude #-}

module UI (runUI) where

import Brick
import qualified Brick.AttrMap as A
import Brick.BChan (BChan, newBChan, writeBChan)
import Brick.Forms (allFieldsValid, formState, handleFormEvent)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Exception (finally)
import qualified Graphics.Vty as V
import Graphics.Vty.CrossPlatform (mkVty)
import Pomodoro
import Relude
import Relude.Extra.Lens
import Sound (playNotificationSound)
import UI.Style (attributes)
import UI.View

data View = Settings | Ready deriving (Eq)

data AppState = AppState
  { currentView :: View,
    pomodoro :: Pomodoro,
    settingsForm :: SettingsForm AppEvent
  }
  deriving (Generic)

data AppEvent = Tick deriving (Eq, Show)

uiApp :: App AppState AppEvent SettingsFormField
uiApp =
  App
    { appDraw = viewUI,
      appChooseCursor = showFirstCursor,
      appHandleEvent = handleEvent,
      appStartEvent = pure (),
      appAttrMap = const $ A.attrMap V.defAttr attributes
    }

runUI :: IO ()
runUI = do
  bchan <- newBChan 1
  ticker <- async $ tickerLoop bchan
  let pomodoro = makePomodoro defaultSettings
  let settingsForm = makePomodoroSettingsForm defaultSettings
  let appState = AppState Ready pomodoro settingsForm
  let makeVty = mkVty V.defaultConfig
  let runAppIO = customMain (Just makeVty) (Just bchan) uiApp appState
  void $ runAppIO `finally` cancel ticker

tickerLoop :: BChan AppEvent -> IO ()
tickerLoop bchan = forever $ do
  threadDelay 1000000
  writeBChan bchan Tick

viewUI :: AppState -> [Widget SettingsFormField]
viewUI (AppState Settings _ form) = [viewPomodoroSettings form]
viewUI (AppState Ready pomodoro _) = [viewPomodoro pomodoro]

handleEvent ::
  BrickEvent SettingsFormField AppEvent -> EventM SettingsFormField AppState ()
handleEvent (VtyEvent (V.EvResize {})) = pure ()
handleEvent e@(VtyEvent (V.EvKey key mods)) = case (key, mods) of
  (V.KEsc, []) -> halt
  (V.KEnter, []) -> do
    AppState v Pomodoro {..} form <- get
    when (v == Settings && allFieldsValid form) $ do
      let newSettings = formState form
      modify $ #pomodoro . #pomodoroSettings .~ newSettings
      modify $ #currentView .~ Ready
      when (pomodoroState == Paused) $ do
        modify $ #pomodoro .~ makePomodoro newSettings
  _ -> do
    v <- gets $ view #currentView
    case (v, key, mods) of
      (Ready, V.KChar ' ', []) -> zoom #pomodoro $ modify startOrPause
      (Ready, V.KChar 'r', []) -> zoom #pomodoro $ modify reset
      (Ready, V.KChar 'q', []) -> halt
      (Ready, V.KChar 's', []) -> do
        AppState _ Pomodoro {..} _ <- get
        modify $ #settingsForm .~ makePomodoroSettingsForm pomodoroSettings
        modify $ #currentView .~ Settings
      (Settings, V.KChar 'r', [V.MCtrl]) -> do
        modify $ #pomodoro . #pomodoroSettings .~ defaultSettings
        modify $ #settingsForm .~ makePomodoroSettingsForm defaultSettings
      (Settings, _, _) -> forwardToForm e
      _ -> pure ()
handleEvent (AppEvent Tick) = do
  modify $ #pomodoro %~ tick
  phase <- gets $ view $ #pomodoro . #pomodoroPhase
  liftIO $ when (phase `elem` [Focus 0, Break 0]) playNotificationSound
handleEvent e@(MouseDown {}) = forwardToForm e
handleEvent e@(MouseUp {}) = forwardToForm e
handleEvent _ = pure ()

forwardToForm ::
  BrickEvent SettingsFormField AppEvent -> EventM SettingsFormField AppState ()
forwardToForm e = zoom #settingsForm $ handleFormEvent e
