-- | Keyboard keys, addressed physically.
--
-- SDL separates a key's physical location (its scancode, stable across
-- keyboard layouts) from the character it produces (its keycode, which follows
-- the layout). This library models scancodes, because that is what games and
-- UI bindings want: the key where W sits on a US keyboard stays W on an
-- AZERTY keyboard.
--
-- 'Key' is a newtype over SDL's scancode with a pattern synonym for every key
-- SDL names. Because pattern synonyms live in the constructor namespace, the
-- names are capitalised and read like the keys they denote:
--
-- > case event of
-- >   KeyDown k | k.key == KeyEscape -> quit
-- >             | k.key == KeySpace  -> jump
-- >   _ -> pure ()
--
-- Physical keys are not characters. Turning key presses into text is the job
-- of SDL's text-input events, which are reported separately.
module SDL3.Middle.Key
  ( Key (..)
  , keyToScancode
  , scancodeToKey
  , keyNameOf

    -- * Named keys
  , pattern Key0
  , pattern Key1
  , pattern Key2
  , pattern Key3
  , pattern Key4
  , pattern Key5
  , pattern Key6
  , pattern Key7
  , pattern Key8
  , pattern Key9
  , pattern KeyA
  , pattern KeyAcBack
  , pattern KeyAcBookmarks
  , pattern KeyAcClose
  , pattern KeyAcExit
  , pattern KeyAcForward
  , pattern KeyAcHome
  , pattern KeyAcNew
  , pattern KeyAcOpen
  , pattern KeyAcPrint
  , pattern KeyAcProperties
  , pattern KeyAcRefresh
  , pattern KeyAcSave
  , pattern KeyAcSearch
  , pattern KeyAcStop
  , pattern KeyAgain
  , pattern KeyAlterase
  , pattern KeyApostrophe
  , pattern KeyApplication
  , pattern KeyB
  , pattern KeyBackslash
  , pattern KeyBackspace
  , pattern KeyC
  , pattern KeyCall
  , pattern KeyCancel
  , pattern KeyCapslock
  , pattern KeyChannelDecrement
  , pattern KeyChannelIncrement
  , pattern KeyClear
  , pattern KeyClearagain
  , pattern KeyComma
  , pattern KeyCopy
  , pattern KeyCount
  , pattern KeyCrsel
  , pattern KeyCurrencysubunit
  , pattern KeyCurrencyunit
  , pattern KeyCut
  , pattern KeyD
  , pattern KeyDecimalseparator
  , pattern KeyDelete
  , pattern KeyCursorDown
  , pattern KeyE
  , pattern KeyEnd
  , pattern KeyEndcall
  , pattern KeyEquals
  , pattern KeyEscape
  , pattern KeyExecute
  , pattern KeyExsel
  , pattern KeyF
  , pattern KeyF1
  , pattern KeyF10
  , pattern KeyF11
  , pattern KeyF12
  , pattern KeyF13
  , pattern KeyF14
  , pattern KeyF15
  , pattern KeyF16
  , pattern KeyF17
  , pattern KeyF18
  , pattern KeyF19
  , pattern KeyF2
  , pattern KeyF20
  , pattern KeyF21
  , pattern KeyF22
  , pattern KeyF23
  , pattern KeyF24
  , pattern KeyF3
  , pattern KeyF4
  , pattern KeyF5
  , pattern KeyF6
  , pattern KeyF7
  , pattern KeyF8
  , pattern KeyF9
  , pattern KeyFind
  , pattern KeyG
  , pattern KeyGrave
  , pattern KeyH
  , pattern KeyHelp
  , pattern KeyHome
  , pattern KeyI
  , pattern KeyInsert
  , pattern KeyInternational1
  , pattern KeyInternational2
  , pattern KeyInternational3
  , pattern KeyInternational4
  , pattern KeyInternational5
  , pattern KeyInternational6
  , pattern KeyInternational7
  , pattern KeyInternational8
  , pattern KeyInternational9
  , pattern KeyJ
  , pattern KeyK
  , pattern KeyKp0
  , pattern KeyKp00
  , pattern KeyKp000
  , pattern KeyKp1
  , pattern KeyKp2
  , pattern KeyKp3
  , pattern KeyKp4
  , pattern KeyKp5
  , pattern KeyKp6
  , pattern KeyKp7
  , pattern KeyKp8
  , pattern KeyKp9
  , pattern KeyKpA
  , pattern KeyKpAmpersand
  , pattern KeyKpAt
  , pattern KeyKpB
  , pattern KeyKpBackspace
  , pattern KeyKpBinary
  , pattern KeyKpC
  , pattern KeyKpClear
  , pattern KeyKpClearentry
  , pattern KeyKpColon
  , pattern KeyKpComma
  , pattern KeyKpD
  , pattern KeyKpDblampersand
  , pattern KeyKpDblverticalbar
  , pattern KeyKpDecimal
  , pattern KeyKpDivide
  , pattern KeyKpE
  , pattern KeyKpEnter
  , pattern KeyKpEquals
  , pattern KeyKpEqualsas400
  , pattern KeyKpExclam
  , pattern KeyKpF
  , pattern KeyKpGreater
  , pattern KeyKpHash
  , pattern KeyKpHexadecimal
  , pattern KeyKpLeftbrace
  , pattern KeyKpLeftparen
  , pattern KeyKpLess
  , pattern KeyKpMemadd
  , pattern KeyKpMemclear
  , pattern KeyKpMemdivide
  , pattern KeyKpMemmultiply
  , pattern KeyKpMemrecall
  , pattern KeyKpMemstore
  , pattern KeyKpMemsubtract
  , pattern KeyKpMinus
  , pattern KeyKpMultiply
  , pattern KeyKpOctal
  , pattern KeyKpPercent
  , pattern KeyKpPeriod
  , pattern KeyKpPlus
  , pattern KeyKpPlusminus
  , pattern KeyKpPower
  , pattern KeyKpRightbrace
  , pattern KeyKpRightparen
  , pattern KeyKpSpace
  , pattern KeyKpTab
  , pattern KeyKpVerticalbar
  , pattern KeyKpXor
  , pattern KeyL
  , pattern KeyLalt
  , pattern KeyLang1
  , pattern KeyLang2
  , pattern KeyLang3
  , pattern KeyLang4
  , pattern KeyLang5
  , pattern KeyLang6
  , pattern KeyLang7
  , pattern KeyLang8
  , pattern KeyLang9
  , pattern KeyLctrl
  , pattern KeyLeft
  , pattern KeyLeftbracket
  , pattern KeyLgui
  , pattern KeyLshift
  , pattern KeyM
  , pattern KeyMediaEject
  , pattern KeyMediaFastForward
  , pattern KeyMediaNextTrack
  , pattern KeyMediaPause
  , pattern KeyMediaPlay
  , pattern KeyMediaPlayPause
  , pattern KeyMediaPreviousTrack
  , pattern KeyMediaRecord
  , pattern KeyMediaRewind
  , pattern KeyMediaSelect
  , pattern KeyMediaStop
  , pattern KeyMenu
  , pattern KeyMinus
  , pattern KeyMode
  , pattern KeyMute
  , pattern KeyN
  , pattern KeyNonusbackslash
  , pattern KeyNonushash
  , pattern KeyNumlockclear
  , pattern KeyO
  , pattern KeyOper
  , pattern KeyOut
  , pattern KeyP
  , pattern KeyPagedown
  , pattern KeyPageup
  , pattern KeyPaste
  , pattern KeyPause
  , pattern KeyPeriod
  , pattern KeyPower
  , pattern KeyPrintscreen
  , pattern KeyPrior
  , pattern KeyQ
  , pattern KeyR
  , pattern KeyRalt
  , pattern KeyRctrl
  , pattern KeyReserved
  , pattern KeyReturn
  , pattern KeyReturn2
  , pattern KeyRgui
  , pattern KeyRight
  , pattern KeyRightbracket
  , pattern KeyRshift
  , pattern KeyS
  , pattern KeyScrolllock
  , pattern KeySelect
  , pattern KeySemicolon
  , pattern KeySeparator
  , pattern KeySlash
  , pattern KeySleep
  , pattern KeySoftleft
  , pattern KeySoftright
  , pattern KeySpace
  , pattern KeyStop
  , pattern KeySysreq
  , pattern KeyT
  , pattern KeyTab
  , pattern KeyThousandsseparator
  , pattern KeyU
  , pattern KeyUndo
  , pattern KeyUnknown
  , pattern KeyCursorUp
  , pattern KeyV
  , pattern KeyVolumedown
  , pattern KeyVolumeup
  , pattern KeyW
  , pattern KeyWake
  , pattern KeyX
  , pattern KeyY
  , pattern KeyZ
  ) where

import Data.Text (Text)

import SDL3.Middle.Internal (peekTextConst)
import SDL3.Sys.Keyboard qualified as SDL.Keyboard
import SDL3.Sys.Scancode qualified as SDL.Scancode

-- | A physical key, identified by its position on the keyboard.
newtype Key = Key SDL.Scancode.SDL_Scancode
  deriving stock (Eq, Ord, Show)

-- | The SDL scancode a key corresponds to.
keyToScancode :: Key -> SDL.Scancode.SDL_Scancode
keyToScancode (Key code) = code

-- | Treat a raw scancode as a 'Key'.
--
-- Anything SDL names has a pattern synonym; this is for codes a program
-- derives at runtime.
scancodeToKey :: SDL.Scancode.SDL_Scancode -> Key
scancodeToKey = Key

-- | The human-readable name of a key, e.g. "Space".
keyNameOf :: Key -> IO Text
keyNameOf (Key code) = peekTextConst =<< SDL.Keyboard.getScancodeNameSafe code

-- | @SDL_SCANCODE_0@
pattern Key0 :: Key
pattern Key0 = Key SDL.Scancode.SDL_SCANCODE_0

-- | @SDL_SCANCODE_1@
pattern Key1 :: Key
pattern Key1 = Key SDL.Scancode.SDL_SCANCODE_1

-- | @SDL_SCANCODE_2@
pattern Key2 :: Key
pattern Key2 = Key SDL.Scancode.SDL_SCANCODE_2

-- | @SDL_SCANCODE_3@
pattern Key3 :: Key
pattern Key3 = Key SDL.Scancode.SDL_SCANCODE_3

-- | @SDL_SCANCODE_4@
pattern Key4 :: Key
pattern Key4 = Key SDL.Scancode.SDL_SCANCODE_4

-- | @SDL_SCANCODE_5@
pattern Key5 :: Key
pattern Key5 = Key SDL.Scancode.SDL_SCANCODE_5

-- | @SDL_SCANCODE_6@
pattern Key6 :: Key
pattern Key6 = Key SDL.Scancode.SDL_SCANCODE_6

-- | @SDL_SCANCODE_7@
pattern Key7 :: Key
pattern Key7 = Key SDL.Scancode.SDL_SCANCODE_7

-- | @SDL_SCANCODE_8@
pattern Key8 :: Key
pattern Key8 = Key SDL.Scancode.SDL_SCANCODE_8

-- | @SDL_SCANCODE_9@
pattern Key9 :: Key
pattern Key9 = Key SDL.Scancode.SDL_SCANCODE_9

-- | @SDL_SCANCODE_A@
pattern KeyA :: Key
pattern KeyA = Key SDL.Scancode.SDL_SCANCODE_A

-- | @SDL_SCANCODE_AC_BACK@
pattern KeyAcBack :: Key
pattern KeyAcBack = Key SDL.Scancode.SDL_SCANCODE_AC_BACK

-- | @SDL_SCANCODE_AC_BOOKMARKS@
pattern KeyAcBookmarks :: Key
pattern KeyAcBookmarks = Key SDL.Scancode.SDL_SCANCODE_AC_BOOKMARKS

-- | @SDL_SCANCODE_AC_CLOSE@
pattern KeyAcClose :: Key
pattern KeyAcClose = Key SDL.Scancode.SDL_SCANCODE_AC_CLOSE

-- | @SDL_SCANCODE_AC_EXIT@
pattern KeyAcExit :: Key
pattern KeyAcExit = Key SDL.Scancode.SDL_SCANCODE_AC_EXIT

-- | @SDL_SCANCODE_AC_FORWARD@
pattern KeyAcForward :: Key
pattern KeyAcForward = Key SDL.Scancode.SDL_SCANCODE_AC_FORWARD

-- | @SDL_SCANCODE_AC_HOME@
pattern KeyAcHome :: Key
pattern KeyAcHome = Key SDL.Scancode.SDL_SCANCODE_AC_HOME

-- | @SDL_SCANCODE_AC_NEW@
pattern KeyAcNew :: Key
pattern KeyAcNew = Key SDL.Scancode.SDL_SCANCODE_AC_NEW

-- | @SDL_SCANCODE_AC_OPEN@
pattern KeyAcOpen :: Key
pattern KeyAcOpen = Key SDL.Scancode.SDL_SCANCODE_AC_OPEN

-- | @SDL_SCANCODE_AC_PRINT@
pattern KeyAcPrint :: Key
pattern KeyAcPrint = Key SDL.Scancode.SDL_SCANCODE_AC_PRINT

-- | @SDL_SCANCODE_AC_PROPERTIES@
pattern KeyAcProperties :: Key
pattern KeyAcProperties = Key SDL.Scancode.SDL_SCANCODE_AC_PROPERTIES

-- | @SDL_SCANCODE_AC_REFRESH@
pattern KeyAcRefresh :: Key
pattern KeyAcRefresh = Key SDL.Scancode.SDL_SCANCODE_AC_REFRESH

-- | @SDL_SCANCODE_AC_SAVE@
pattern KeyAcSave :: Key
pattern KeyAcSave = Key SDL.Scancode.SDL_SCANCODE_AC_SAVE

-- | @SDL_SCANCODE_AC_SEARCH@
pattern KeyAcSearch :: Key
pattern KeyAcSearch = Key SDL.Scancode.SDL_SCANCODE_AC_SEARCH

-- | @SDL_SCANCODE_AC_STOP@
pattern KeyAcStop :: Key
pattern KeyAcStop = Key SDL.Scancode.SDL_SCANCODE_AC_STOP

-- | @SDL_SCANCODE_AGAIN@
pattern KeyAgain :: Key
pattern KeyAgain = Key SDL.Scancode.SDL_SCANCODE_AGAIN

-- | @SDL_SCANCODE_ALTERASE@
pattern KeyAlterase :: Key
pattern KeyAlterase = Key SDL.Scancode.SDL_SCANCODE_ALTERASE

-- | @SDL_SCANCODE_APOSTROPHE@
pattern KeyApostrophe :: Key
pattern KeyApostrophe = Key SDL.Scancode.SDL_SCANCODE_APOSTROPHE

-- | @SDL_SCANCODE_APPLICATION@
pattern KeyApplication :: Key
pattern KeyApplication = Key SDL.Scancode.SDL_SCANCODE_APPLICATION

-- | @SDL_SCANCODE_B@
pattern KeyB :: Key
pattern KeyB = Key SDL.Scancode.SDL_SCANCODE_B

-- | @SDL_SCANCODE_BACKSLASH@
pattern KeyBackslash :: Key
pattern KeyBackslash = Key SDL.Scancode.SDL_SCANCODE_BACKSLASH

-- | @SDL_SCANCODE_BACKSPACE@
pattern KeyBackspace :: Key
pattern KeyBackspace = Key SDL.Scancode.SDL_SCANCODE_BACKSPACE

-- | @SDL_SCANCODE_C@
pattern KeyC :: Key
pattern KeyC = Key SDL.Scancode.SDL_SCANCODE_C

-- | @SDL_SCANCODE_CALL@
pattern KeyCall :: Key
pattern KeyCall = Key SDL.Scancode.SDL_SCANCODE_CALL

-- | @SDL_SCANCODE_CANCEL@
pattern KeyCancel :: Key
pattern KeyCancel = Key SDL.Scancode.SDL_SCANCODE_CANCEL

-- | @SDL_SCANCODE_CAPSLOCK@
pattern KeyCapslock :: Key
pattern KeyCapslock = Key SDL.Scancode.SDL_SCANCODE_CAPSLOCK

-- | @SDL_SCANCODE_CHANNEL_DECREMENT@
pattern KeyChannelDecrement :: Key
pattern KeyChannelDecrement = Key SDL.Scancode.SDL_SCANCODE_CHANNEL_DECREMENT

-- | @SDL_SCANCODE_CHANNEL_INCREMENT@
pattern KeyChannelIncrement :: Key
pattern KeyChannelIncrement = Key SDL.Scancode.SDL_SCANCODE_CHANNEL_INCREMENT

-- | @SDL_SCANCODE_CLEAR@
pattern KeyClear :: Key
pattern KeyClear = Key SDL.Scancode.SDL_SCANCODE_CLEAR

-- | @SDL_SCANCODE_CLEARAGAIN@
pattern KeyClearagain :: Key
pattern KeyClearagain = Key SDL.Scancode.SDL_SCANCODE_CLEARAGAIN

-- | @SDL_SCANCODE_COMMA@
pattern KeyComma :: Key
pattern KeyComma = Key SDL.Scancode.SDL_SCANCODE_COMMA

-- | @SDL_SCANCODE_COPY@
pattern KeyCopy :: Key
pattern KeyCopy = Key SDL.Scancode.SDL_SCANCODE_COPY

-- | @SDL_SCANCODE_COUNT@
pattern KeyCount :: Key
pattern KeyCount = Key SDL.Scancode.SDL_SCANCODE_COUNT

-- | @SDL_SCANCODE_CRSEL@
pattern KeyCrsel :: Key
pattern KeyCrsel = Key SDL.Scancode.SDL_SCANCODE_CRSEL

-- | @SDL_SCANCODE_CURRENCYSUBUNIT@
pattern KeyCurrencysubunit :: Key
pattern KeyCurrencysubunit = Key SDL.Scancode.SDL_SCANCODE_CURRENCYSUBUNIT

-- | @SDL_SCANCODE_CURRENCYUNIT@
pattern KeyCurrencyunit :: Key
pattern KeyCurrencyunit = Key SDL.Scancode.SDL_SCANCODE_CURRENCYUNIT

-- | @SDL_SCANCODE_CUT@
pattern KeyCut :: Key
pattern KeyCut = Key SDL.Scancode.SDL_SCANCODE_CUT

-- | @SDL_SCANCODE_D@
pattern KeyD :: Key
pattern KeyD = Key SDL.Scancode.SDL_SCANCODE_D

-- | @SDL_SCANCODE_DECIMALSEPARATOR@
pattern KeyDecimalseparator :: Key
pattern KeyDecimalseparator = Key SDL.Scancode.SDL_SCANCODE_DECIMALSEPARATOR

-- | @SDL_SCANCODE_DELETE@
pattern KeyDelete :: Key
pattern KeyDelete = Key SDL.Scancode.SDL_SCANCODE_DELETE

-- | @SDL_SCANCODE_DOWN@
pattern KeyCursorDown :: Key
pattern KeyCursorDown = Key SDL.Scancode.SDL_SCANCODE_DOWN

-- | @SDL_SCANCODE_E@
pattern KeyE :: Key
pattern KeyE = Key SDL.Scancode.SDL_SCANCODE_E

-- | @SDL_SCANCODE_END@
pattern KeyEnd :: Key
pattern KeyEnd = Key SDL.Scancode.SDL_SCANCODE_END

-- | @SDL_SCANCODE_ENDCALL@
pattern KeyEndcall :: Key
pattern KeyEndcall = Key SDL.Scancode.SDL_SCANCODE_ENDCALL

-- | @SDL_SCANCODE_EQUALS@
pattern KeyEquals :: Key
pattern KeyEquals = Key SDL.Scancode.SDL_SCANCODE_EQUALS

-- | @SDL_SCANCODE_ESCAPE@
pattern KeyEscape :: Key
pattern KeyEscape = Key SDL.Scancode.SDL_SCANCODE_ESCAPE

-- | @SDL_SCANCODE_EXECUTE@
pattern KeyExecute :: Key
pattern KeyExecute = Key SDL.Scancode.SDL_SCANCODE_EXECUTE

-- | @SDL_SCANCODE_EXSEL@
pattern KeyExsel :: Key
pattern KeyExsel = Key SDL.Scancode.SDL_SCANCODE_EXSEL

-- | @SDL_SCANCODE_F@
pattern KeyF :: Key
pattern KeyF = Key SDL.Scancode.SDL_SCANCODE_F

-- | @SDL_SCANCODE_F1@
pattern KeyF1 :: Key
pattern KeyF1 = Key SDL.Scancode.SDL_SCANCODE_F1

-- | @SDL_SCANCODE_F10@
pattern KeyF10 :: Key
pattern KeyF10 = Key SDL.Scancode.SDL_SCANCODE_F10

-- | @SDL_SCANCODE_F11@
pattern KeyF11 :: Key
pattern KeyF11 = Key SDL.Scancode.SDL_SCANCODE_F11

-- | @SDL_SCANCODE_F12@
pattern KeyF12 :: Key
pattern KeyF12 = Key SDL.Scancode.SDL_SCANCODE_F12

-- | @SDL_SCANCODE_F13@
pattern KeyF13 :: Key
pattern KeyF13 = Key SDL.Scancode.SDL_SCANCODE_F13

-- | @SDL_SCANCODE_F14@
pattern KeyF14 :: Key
pattern KeyF14 = Key SDL.Scancode.SDL_SCANCODE_F14

-- | @SDL_SCANCODE_F15@
pattern KeyF15 :: Key
pattern KeyF15 = Key SDL.Scancode.SDL_SCANCODE_F15

-- | @SDL_SCANCODE_F16@
pattern KeyF16 :: Key
pattern KeyF16 = Key SDL.Scancode.SDL_SCANCODE_F16

-- | @SDL_SCANCODE_F17@
pattern KeyF17 :: Key
pattern KeyF17 = Key SDL.Scancode.SDL_SCANCODE_F17

-- | @SDL_SCANCODE_F18@
pattern KeyF18 :: Key
pattern KeyF18 = Key SDL.Scancode.SDL_SCANCODE_F18

-- | @SDL_SCANCODE_F19@
pattern KeyF19 :: Key
pattern KeyF19 = Key SDL.Scancode.SDL_SCANCODE_F19

-- | @SDL_SCANCODE_F2@
pattern KeyF2 :: Key
pattern KeyF2 = Key SDL.Scancode.SDL_SCANCODE_F2

-- | @SDL_SCANCODE_F20@
pattern KeyF20 :: Key
pattern KeyF20 = Key SDL.Scancode.SDL_SCANCODE_F20

-- | @SDL_SCANCODE_F21@
pattern KeyF21 :: Key
pattern KeyF21 = Key SDL.Scancode.SDL_SCANCODE_F21

-- | @SDL_SCANCODE_F22@
pattern KeyF22 :: Key
pattern KeyF22 = Key SDL.Scancode.SDL_SCANCODE_F22

-- | @SDL_SCANCODE_F23@
pattern KeyF23 :: Key
pattern KeyF23 = Key SDL.Scancode.SDL_SCANCODE_F23

-- | @SDL_SCANCODE_F24@
pattern KeyF24 :: Key
pattern KeyF24 = Key SDL.Scancode.SDL_SCANCODE_F24

-- | @SDL_SCANCODE_F3@
pattern KeyF3 :: Key
pattern KeyF3 = Key SDL.Scancode.SDL_SCANCODE_F3

-- | @SDL_SCANCODE_F4@
pattern KeyF4 :: Key
pattern KeyF4 = Key SDL.Scancode.SDL_SCANCODE_F4

-- | @SDL_SCANCODE_F5@
pattern KeyF5 :: Key
pattern KeyF5 = Key SDL.Scancode.SDL_SCANCODE_F5

-- | @SDL_SCANCODE_F6@
pattern KeyF6 :: Key
pattern KeyF6 = Key SDL.Scancode.SDL_SCANCODE_F6

-- | @SDL_SCANCODE_F7@
pattern KeyF7 :: Key
pattern KeyF7 = Key SDL.Scancode.SDL_SCANCODE_F7

-- | @SDL_SCANCODE_F8@
pattern KeyF8 :: Key
pattern KeyF8 = Key SDL.Scancode.SDL_SCANCODE_F8

-- | @SDL_SCANCODE_F9@
pattern KeyF9 :: Key
pattern KeyF9 = Key SDL.Scancode.SDL_SCANCODE_F9

-- | @SDL_SCANCODE_FIND@
pattern KeyFind :: Key
pattern KeyFind = Key SDL.Scancode.SDL_SCANCODE_FIND

-- | @SDL_SCANCODE_G@
pattern KeyG :: Key
pattern KeyG = Key SDL.Scancode.SDL_SCANCODE_G

-- | @SDL_SCANCODE_GRAVE@
pattern KeyGrave :: Key
pattern KeyGrave = Key SDL.Scancode.SDL_SCANCODE_GRAVE

-- | @SDL_SCANCODE_H@
pattern KeyH :: Key
pattern KeyH = Key SDL.Scancode.SDL_SCANCODE_H

-- | @SDL_SCANCODE_HELP@
pattern KeyHelp :: Key
pattern KeyHelp = Key SDL.Scancode.SDL_SCANCODE_HELP

-- | @SDL_SCANCODE_HOME@
pattern KeyHome :: Key
pattern KeyHome = Key SDL.Scancode.SDL_SCANCODE_HOME

-- | @SDL_SCANCODE_I@
pattern KeyI :: Key
pattern KeyI = Key SDL.Scancode.SDL_SCANCODE_I

-- | @SDL_SCANCODE_INSERT@
pattern KeyInsert :: Key
pattern KeyInsert = Key SDL.Scancode.SDL_SCANCODE_INSERT

-- | @SDL_SCANCODE_INTERNATIONAL1@
pattern KeyInternational1 :: Key
pattern KeyInternational1 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL1

-- | @SDL_SCANCODE_INTERNATIONAL2@
pattern KeyInternational2 :: Key
pattern KeyInternational2 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL2

-- | @SDL_SCANCODE_INTERNATIONAL3@
pattern KeyInternational3 :: Key
pattern KeyInternational3 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL3

-- | @SDL_SCANCODE_INTERNATIONAL4@
pattern KeyInternational4 :: Key
pattern KeyInternational4 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL4

-- | @SDL_SCANCODE_INTERNATIONAL5@
pattern KeyInternational5 :: Key
pattern KeyInternational5 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL5

-- | @SDL_SCANCODE_INTERNATIONAL6@
pattern KeyInternational6 :: Key
pattern KeyInternational6 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL6

-- | @SDL_SCANCODE_INTERNATIONAL7@
pattern KeyInternational7 :: Key
pattern KeyInternational7 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL7

-- | @SDL_SCANCODE_INTERNATIONAL8@
pattern KeyInternational8 :: Key
pattern KeyInternational8 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL8

-- | @SDL_SCANCODE_INTERNATIONAL9@
pattern KeyInternational9 :: Key
pattern KeyInternational9 = Key SDL.Scancode.SDL_SCANCODE_INTERNATIONAL9

-- | @SDL_SCANCODE_J@
pattern KeyJ :: Key
pattern KeyJ = Key SDL.Scancode.SDL_SCANCODE_J

-- | @SDL_SCANCODE_K@
pattern KeyK :: Key
pattern KeyK = Key SDL.Scancode.SDL_SCANCODE_K

-- | @SDL_SCANCODE_KP_0@
pattern KeyKp0 :: Key
pattern KeyKp0 = Key SDL.Scancode.SDL_SCANCODE_KP_0

-- | @SDL_SCANCODE_KP_00@
pattern KeyKp00 :: Key
pattern KeyKp00 = Key SDL.Scancode.SDL_SCANCODE_KP_00

-- | @SDL_SCANCODE_KP_000@
pattern KeyKp000 :: Key
pattern KeyKp000 = Key SDL.Scancode.SDL_SCANCODE_KP_000

-- | @SDL_SCANCODE_KP_1@
pattern KeyKp1 :: Key
pattern KeyKp1 = Key SDL.Scancode.SDL_SCANCODE_KP_1

-- | @SDL_SCANCODE_KP_2@
pattern KeyKp2 :: Key
pattern KeyKp2 = Key SDL.Scancode.SDL_SCANCODE_KP_2

-- | @SDL_SCANCODE_KP_3@
pattern KeyKp3 :: Key
pattern KeyKp3 = Key SDL.Scancode.SDL_SCANCODE_KP_3

-- | @SDL_SCANCODE_KP_4@
pattern KeyKp4 :: Key
pattern KeyKp4 = Key SDL.Scancode.SDL_SCANCODE_KP_4

-- | @SDL_SCANCODE_KP_5@
pattern KeyKp5 :: Key
pattern KeyKp5 = Key SDL.Scancode.SDL_SCANCODE_KP_5

-- | @SDL_SCANCODE_KP_6@
pattern KeyKp6 :: Key
pattern KeyKp6 = Key SDL.Scancode.SDL_SCANCODE_KP_6

-- | @SDL_SCANCODE_KP_7@
pattern KeyKp7 :: Key
pattern KeyKp7 = Key SDL.Scancode.SDL_SCANCODE_KP_7

-- | @SDL_SCANCODE_KP_8@
pattern KeyKp8 :: Key
pattern KeyKp8 = Key SDL.Scancode.SDL_SCANCODE_KP_8

-- | @SDL_SCANCODE_KP_9@
pattern KeyKp9 :: Key
pattern KeyKp9 = Key SDL.Scancode.SDL_SCANCODE_KP_9

-- | @SDL_SCANCODE_KP_A@
pattern KeyKpA :: Key
pattern KeyKpA = Key SDL.Scancode.SDL_SCANCODE_KP_A

-- | @SDL_SCANCODE_KP_AMPERSAND@
pattern KeyKpAmpersand :: Key
pattern KeyKpAmpersand = Key SDL.Scancode.SDL_SCANCODE_KP_AMPERSAND

-- | @SDL_SCANCODE_KP_AT@
pattern KeyKpAt :: Key
pattern KeyKpAt = Key SDL.Scancode.SDL_SCANCODE_KP_AT

-- | @SDL_SCANCODE_KP_B@
pattern KeyKpB :: Key
pattern KeyKpB = Key SDL.Scancode.SDL_SCANCODE_KP_B

-- | @SDL_SCANCODE_KP_BACKSPACE@
pattern KeyKpBackspace :: Key
pattern KeyKpBackspace = Key SDL.Scancode.SDL_SCANCODE_KP_BACKSPACE

-- | @SDL_SCANCODE_KP_BINARY@
pattern KeyKpBinary :: Key
pattern KeyKpBinary = Key SDL.Scancode.SDL_SCANCODE_KP_BINARY

-- | @SDL_SCANCODE_KP_C@
pattern KeyKpC :: Key
pattern KeyKpC = Key SDL.Scancode.SDL_SCANCODE_KP_C

-- | @SDL_SCANCODE_KP_CLEAR@
pattern KeyKpClear :: Key
pattern KeyKpClear = Key SDL.Scancode.SDL_SCANCODE_KP_CLEAR

-- | @SDL_SCANCODE_KP_CLEARENTRY@
pattern KeyKpClearentry :: Key
pattern KeyKpClearentry = Key SDL.Scancode.SDL_SCANCODE_KP_CLEARENTRY

-- | @SDL_SCANCODE_KP_COLON@
pattern KeyKpColon :: Key
pattern KeyKpColon = Key SDL.Scancode.SDL_SCANCODE_KP_COLON

-- | @SDL_SCANCODE_KP_COMMA@
pattern KeyKpComma :: Key
pattern KeyKpComma = Key SDL.Scancode.SDL_SCANCODE_KP_COMMA

-- | @SDL_SCANCODE_KP_D@
pattern KeyKpD :: Key
pattern KeyKpD = Key SDL.Scancode.SDL_SCANCODE_KP_D

-- | @SDL_SCANCODE_KP_DBLAMPERSAND@
pattern KeyKpDblampersand :: Key
pattern KeyKpDblampersand = Key SDL.Scancode.SDL_SCANCODE_KP_DBLAMPERSAND

-- | @SDL_SCANCODE_KP_DBLVERTICALBAR@
pattern KeyKpDblverticalbar :: Key
pattern KeyKpDblverticalbar = Key SDL.Scancode.SDL_SCANCODE_KP_DBLVERTICALBAR

-- | @SDL_SCANCODE_KP_DECIMAL@
pattern KeyKpDecimal :: Key
pattern KeyKpDecimal = Key SDL.Scancode.SDL_SCANCODE_KP_DECIMAL

-- | @SDL_SCANCODE_KP_DIVIDE@
pattern KeyKpDivide :: Key
pattern KeyKpDivide = Key SDL.Scancode.SDL_SCANCODE_KP_DIVIDE

-- | @SDL_SCANCODE_KP_E@
pattern KeyKpE :: Key
pattern KeyKpE = Key SDL.Scancode.SDL_SCANCODE_KP_E

-- | @SDL_SCANCODE_KP_ENTER@
pattern KeyKpEnter :: Key
pattern KeyKpEnter = Key SDL.Scancode.SDL_SCANCODE_KP_ENTER

-- | @SDL_SCANCODE_KP_EQUALS@
pattern KeyKpEquals :: Key
pattern KeyKpEquals = Key SDL.Scancode.SDL_SCANCODE_KP_EQUALS

-- | @SDL_SCANCODE_KP_EQUALSAS400@
pattern KeyKpEqualsas400 :: Key
pattern KeyKpEqualsas400 = Key SDL.Scancode.SDL_SCANCODE_KP_EQUALSAS400

-- | @SDL_SCANCODE_KP_EXCLAM@
pattern KeyKpExclam :: Key
pattern KeyKpExclam = Key SDL.Scancode.SDL_SCANCODE_KP_EXCLAM

-- | @SDL_SCANCODE_KP_F@
pattern KeyKpF :: Key
pattern KeyKpF = Key SDL.Scancode.SDL_SCANCODE_KP_F

-- | @SDL_SCANCODE_KP_GREATER@
pattern KeyKpGreater :: Key
pattern KeyKpGreater = Key SDL.Scancode.SDL_SCANCODE_KP_GREATER

-- | @SDL_SCANCODE_KP_HASH@
pattern KeyKpHash :: Key
pattern KeyKpHash = Key SDL.Scancode.SDL_SCANCODE_KP_HASH

-- | @SDL_SCANCODE_KP_HEXADECIMAL@
pattern KeyKpHexadecimal :: Key
pattern KeyKpHexadecimal = Key SDL.Scancode.SDL_SCANCODE_KP_HEXADECIMAL

-- | @SDL_SCANCODE_KP_LEFTBRACE@
pattern KeyKpLeftbrace :: Key
pattern KeyKpLeftbrace = Key SDL.Scancode.SDL_SCANCODE_KP_LEFTBRACE

-- | @SDL_SCANCODE_KP_LEFTPAREN@
pattern KeyKpLeftparen :: Key
pattern KeyKpLeftparen = Key SDL.Scancode.SDL_SCANCODE_KP_LEFTPAREN

-- | @SDL_SCANCODE_KP_LESS@
pattern KeyKpLess :: Key
pattern KeyKpLess = Key SDL.Scancode.SDL_SCANCODE_KP_LESS

-- | @SDL_SCANCODE_KP_MEMADD@
pattern KeyKpMemadd :: Key
pattern KeyKpMemadd = Key SDL.Scancode.SDL_SCANCODE_KP_MEMADD

-- | @SDL_SCANCODE_KP_MEMCLEAR@
pattern KeyKpMemclear :: Key
pattern KeyKpMemclear = Key SDL.Scancode.SDL_SCANCODE_KP_MEMCLEAR

-- | @SDL_SCANCODE_KP_MEMDIVIDE@
pattern KeyKpMemdivide :: Key
pattern KeyKpMemdivide = Key SDL.Scancode.SDL_SCANCODE_KP_MEMDIVIDE

-- | @SDL_SCANCODE_KP_MEMMULTIPLY@
pattern KeyKpMemmultiply :: Key
pattern KeyKpMemmultiply = Key SDL.Scancode.SDL_SCANCODE_KP_MEMMULTIPLY

-- | @SDL_SCANCODE_KP_MEMRECALL@
pattern KeyKpMemrecall :: Key
pattern KeyKpMemrecall = Key SDL.Scancode.SDL_SCANCODE_KP_MEMRECALL

-- | @SDL_SCANCODE_KP_MEMSTORE@
pattern KeyKpMemstore :: Key
pattern KeyKpMemstore = Key SDL.Scancode.SDL_SCANCODE_KP_MEMSTORE

-- | @SDL_SCANCODE_KP_MEMSUBTRACT@
pattern KeyKpMemsubtract :: Key
pattern KeyKpMemsubtract = Key SDL.Scancode.SDL_SCANCODE_KP_MEMSUBTRACT

-- | @SDL_SCANCODE_KP_MINUS@
pattern KeyKpMinus :: Key
pattern KeyKpMinus = Key SDL.Scancode.SDL_SCANCODE_KP_MINUS

-- | @SDL_SCANCODE_KP_MULTIPLY@
pattern KeyKpMultiply :: Key
pattern KeyKpMultiply = Key SDL.Scancode.SDL_SCANCODE_KP_MULTIPLY

-- | @SDL_SCANCODE_KP_OCTAL@
pattern KeyKpOctal :: Key
pattern KeyKpOctal = Key SDL.Scancode.SDL_SCANCODE_KP_OCTAL

-- | @SDL_SCANCODE_KP_PERCENT@
pattern KeyKpPercent :: Key
pattern KeyKpPercent = Key SDL.Scancode.SDL_SCANCODE_KP_PERCENT

-- | @SDL_SCANCODE_KP_PERIOD@
pattern KeyKpPeriod :: Key
pattern KeyKpPeriod = Key SDL.Scancode.SDL_SCANCODE_KP_PERIOD

-- | @SDL_SCANCODE_KP_PLUS@
pattern KeyKpPlus :: Key
pattern KeyKpPlus = Key SDL.Scancode.SDL_SCANCODE_KP_PLUS

-- | @SDL_SCANCODE_KP_PLUSMINUS@
pattern KeyKpPlusminus :: Key
pattern KeyKpPlusminus = Key SDL.Scancode.SDL_SCANCODE_KP_PLUSMINUS

-- | @SDL_SCANCODE_KP_POWER@
pattern KeyKpPower :: Key
pattern KeyKpPower = Key SDL.Scancode.SDL_SCANCODE_KP_POWER

-- | @SDL_SCANCODE_KP_RIGHTBRACE@
pattern KeyKpRightbrace :: Key
pattern KeyKpRightbrace = Key SDL.Scancode.SDL_SCANCODE_KP_RIGHTBRACE

-- | @SDL_SCANCODE_KP_RIGHTPAREN@
pattern KeyKpRightparen :: Key
pattern KeyKpRightparen = Key SDL.Scancode.SDL_SCANCODE_KP_RIGHTPAREN

-- | @SDL_SCANCODE_KP_SPACE@
pattern KeyKpSpace :: Key
pattern KeyKpSpace = Key SDL.Scancode.SDL_SCANCODE_KP_SPACE

-- | @SDL_SCANCODE_KP_TAB@
pattern KeyKpTab :: Key
pattern KeyKpTab = Key SDL.Scancode.SDL_SCANCODE_KP_TAB

-- | @SDL_SCANCODE_KP_VERTICALBAR@
pattern KeyKpVerticalbar :: Key
pattern KeyKpVerticalbar = Key SDL.Scancode.SDL_SCANCODE_KP_VERTICALBAR

-- | @SDL_SCANCODE_KP_XOR@
pattern KeyKpXor :: Key
pattern KeyKpXor = Key SDL.Scancode.SDL_SCANCODE_KP_XOR

-- | @SDL_SCANCODE_L@
pattern KeyL :: Key
pattern KeyL = Key SDL.Scancode.SDL_SCANCODE_L

-- | @SDL_SCANCODE_LALT@
pattern KeyLalt :: Key
pattern KeyLalt = Key SDL.Scancode.SDL_SCANCODE_LALT

-- | @SDL_SCANCODE_LANG1@
pattern KeyLang1 :: Key
pattern KeyLang1 = Key SDL.Scancode.SDL_SCANCODE_LANG1

-- | @SDL_SCANCODE_LANG2@
pattern KeyLang2 :: Key
pattern KeyLang2 = Key SDL.Scancode.SDL_SCANCODE_LANG2

-- | @SDL_SCANCODE_LANG3@
pattern KeyLang3 :: Key
pattern KeyLang3 = Key SDL.Scancode.SDL_SCANCODE_LANG3

-- | @SDL_SCANCODE_LANG4@
pattern KeyLang4 :: Key
pattern KeyLang4 = Key SDL.Scancode.SDL_SCANCODE_LANG4

-- | @SDL_SCANCODE_LANG5@
pattern KeyLang5 :: Key
pattern KeyLang5 = Key SDL.Scancode.SDL_SCANCODE_LANG5

-- | @SDL_SCANCODE_LANG6@
pattern KeyLang6 :: Key
pattern KeyLang6 = Key SDL.Scancode.SDL_SCANCODE_LANG6

-- | @SDL_SCANCODE_LANG7@
pattern KeyLang7 :: Key
pattern KeyLang7 = Key SDL.Scancode.SDL_SCANCODE_LANG7

-- | @SDL_SCANCODE_LANG8@
pattern KeyLang8 :: Key
pattern KeyLang8 = Key SDL.Scancode.SDL_SCANCODE_LANG8

-- | @SDL_SCANCODE_LANG9@
pattern KeyLang9 :: Key
pattern KeyLang9 = Key SDL.Scancode.SDL_SCANCODE_LANG9

-- | @SDL_SCANCODE_LCTRL@
pattern KeyLctrl :: Key
pattern KeyLctrl = Key SDL.Scancode.SDL_SCANCODE_LCTRL

-- | @SDL_SCANCODE_LEFT@
pattern KeyLeft :: Key
pattern KeyLeft = Key SDL.Scancode.SDL_SCANCODE_LEFT

-- | @SDL_SCANCODE_LEFTBRACKET@
pattern KeyLeftbracket :: Key
pattern KeyLeftbracket = Key SDL.Scancode.SDL_SCANCODE_LEFTBRACKET

-- | @SDL_SCANCODE_LGUI@
pattern KeyLgui :: Key
pattern KeyLgui = Key SDL.Scancode.SDL_SCANCODE_LGUI

-- | @SDL_SCANCODE_LSHIFT@
pattern KeyLshift :: Key
pattern KeyLshift = Key SDL.Scancode.SDL_SCANCODE_LSHIFT

-- | @SDL_SCANCODE_M@
pattern KeyM :: Key
pattern KeyM = Key SDL.Scancode.SDL_SCANCODE_M

-- | @SDL_SCANCODE_MEDIA_EJECT@
pattern KeyMediaEject :: Key
pattern KeyMediaEject = Key SDL.Scancode.SDL_SCANCODE_MEDIA_EJECT

-- | @SDL_SCANCODE_MEDIA_FAST_FORWARD@
pattern KeyMediaFastForward :: Key
pattern KeyMediaFastForward = Key SDL.Scancode.SDL_SCANCODE_MEDIA_FAST_FORWARD

-- | @SDL_SCANCODE_MEDIA_NEXT_TRACK@
pattern KeyMediaNextTrack :: Key
pattern KeyMediaNextTrack = Key SDL.Scancode.SDL_SCANCODE_MEDIA_NEXT_TRACK

-- | @SDL_SCANCODE_MEDIA_PAUSE@
pattern KeyMediaPause :: Key
pattern KeyMediaPause = Key SDL.Scancode.SDL_SCANCODE_MEDIA_PAUSE

-- | @SDL_SCANCODE_MEDIA_PLAY@
pattern KeyMediaPlay :: Key
pattern KeyMediaPlay = Key SDL.Scancode.SDL_SCANCODE_MEDIA_PLAY

-- | @SDL_SCANCODE_MEDIA_PLAY_PAUSE@
pattern KeyMediaPlayPause :: Key
pattern KeyMediaPlayPause = Key SDL.Scancode.SDL_SCANCODE_MEDIA_PLAY_PAUSE

-- | @SDL_SCANCODE_MEDIA_PREVIOUS_TRACK@
pattern KeyMediaPreviousTrack :: Key
pattern KeyMediaPreviousTrack = Key SDL.Scancode.SDL_SCANCODE_MEDIA_PREVIOUS_TRACK

-- | @SDL_SCANCODE_MEDIA_RECORD@
pattern KeyMediaRecord :: Key
pattern KeyMediaRecord = Key SDL.Scancode.SDL_SCANCODE_MEDIA_RECORD

-- | @SDL_SCANCODE_MEDIA_REWIND@
pattern KeyMediaRewind :: Key
pattern KeyMediaRewind = Key SDL.Scancode.SDL_SCANCODE_MEDIA_REWIND

-- | @SDL_SCANCODE_MEDIA_SELECT@
pattern KeyMediaSelect :: Key
pattern KeyMediaSelect = Key SDL.Scancode.SDL_SCANCODE_MEDIA_SELECT

-- | @SDL_SCANCODE_MEDIA_STOP@
pattern KeyMediaStop :: Key
pattern KeyMediaStop = Key SDL.Scancode.SDL_SCANCODE_MEDIA_STOP

-- | @SDL_SCANCODE_MENU@
pattern KeyMenu :: Key
pattern KeyMenu = Key SDL.Scancode.SDL_SCANCODE_MENU

-- | @SDL_SCANCODE_MINUS@
pattern KeyMinus :: Key
pattern KeyMinus = Key SDL.Scancode.SDL_SCANCODE_MINUS

-- | @SDL_SCANCODE_MODE@
pattern KeyMode :: Key
pattern KeyMode = Key SDL.Scancode.SDL_SCANCODE_MODE

-- | @SDL_SCANCODE_MUTE@
pattern KeyMute :: Key
pattern KeyMute = Key SDL.Scancode.SDL_SCANCODE_MUTE

-- | @SDL_SCANCODE_N@
pattern KeyN :: Key
pattern KeyN = Key SDL.Scancode.SDL_SCANCODE_N

-- | @SDL_SCANCODE_NONUSBACKSLASH@
pattern KeyNonusbackslash :: Key
pattern KeyNonusbackslash = Key SDL.Scancode.SDL_SCANCODE_NONUSBACKSLASH

-- | @SDL_SCANCODE_NONUSHASH@
pattern KeyNonushash :: Key
pattern KeyNonushash = Key SDL.Scancode.SDL_SCANCODE_NONUSHASH

-- | @SDL_SCANCODE_NUMLOCKCLEAR@
pattern KeyNumlockclear :: Key
pattern KeyNumlockclear = Key SDL.Scancode.SDL_SCANCODE_NUMLOCKCLEAR

-- | @SDL_SCANCODE_O@
pattern KeyO :: Key
pattern KeyO = Key SDL.Scancode.SDL_SCANCODE_O

-- | @SDL_SCANCODE_OPER@
pattern KeyOper :: Key
pattern KeyOper = Key SDL.Scancode.SDL_SCANCODE_OPER

-- | @SDL_SCANCODE_OUT@
pattern KeyOut :: Key
pattern KeyOut = Key SDL.Scancode.SDL_SCANCODE_OUT

-- | @SDL_SCANCODE_P@
pattern KeyP :: Key
pattern KeyP = Key SDL.Scancode.SDL_SCANCODE_P

-- | @SDL_SCANCODE_PAGEDOWN@
pattern KeyPagedown :: Key
pattern KeyPagedown = Key SDL.Scancode.SDL_SCANCODE_PAGEDOWN

-- | @SDL_SCANCODE_PAGEUP@
pattern KeyPageup :: Key
pattern KeyPageup = Key SDL.Scancode.SDL_SCANCODE_PAGEUP

-- | @SDL_SCANCODE_PASTE@
pattern KeyPaste :: Key
pattern KeyPaste = Key SDL.Scancode.SDL_SCANCODE_PASTE

-- | @SDL_SCANCODE_PAUSE@
pattern KeyPause :: Key
pattern KeyPause = Key SDL.Scancode.SDL_SCANCODE_PAUSE

-- | @SDL_SCANCODE_PERIOD@
pattern KeyPeriod :: Key
pattern KeyPeriod = Key SDL.Scancode.SDL_SCANCODE_PERIOD

-- | @SDL_SCANCODE_POWER@
pattern KeyPower :: Key
pattern KeyPower = Key SDL.Scancode.SDL_SCANCODE_POWER

-- | @SDL_SCANCODE_PRINTSCREEN@
pattern KeyPrintscreen :: Key
pattern KeyPrintscreen = Key SDL.Scancode.SDL_SCANCODE_PRINTSCREEN

-- | @SDL_SCANCODE_PRIOR@
pattern KeyPrior :: Key
pattern KeyPrior = Key SDL.Scancode.SDL_SCANCODE_PRIOR

-- | @SDL_SCANCODE_Q@
pattern KeyQ :: Key
pattern KeyQ = Key SDL.Scancode.SDL_SCANCODE_Q

-- | @SDL_SCANCODE_R@
pattern KeyR :: Key
pattern KeyR = Key SDL.Scancode.SDL_SCANCODE_R

-- | @SDL_SCANCODE_RALT@
pattern KeyRalt :: Key
pattern KeyRalt = Key SDL.Scancode.SDL_SCANCODE_RALT

-- | @SDL_SCANCODE_RCTRL@
pattern KeyRctrl :: Key
pattern KeyRctrl = Key SDL.Scancode.SDL_SCANCODE_RCTRL

-- | @SDL_SCANCODE_RESERVED@
pattern KeyReserved :: Key
pattern KeyReserved = Key SDL.Scancode.SDL_SCANCODE_RESERVED

-- | @SDL_SCANCODE_RETURN@
pattern KeyReturn :: Key
pattern KeyReturn = Key SDL.Scancode.SDL_SCANCODE_RETURN

-- | @SDL_SCANCODE_RETURN2@
pattern KeyReturn2 :: Key
pattern KeyReturn2 = Key SDL.Scancode.SDL_SCANCODE_RETURN2

-- | @SDL_SCANCODE_RGUI@
pattern KeyRgui :: Key
pattern KeyRgui = Key SDL.Scancode.SDL_SCANCODE_RGUI

-- | @SDL_SCANCODE_RIGHT@
pattern KeyRight :: Key
pattern KeyRight = Key SDL.Scancode.SDL_SCANCODE_RIGHT

-- | @SDL_SCANCODE_RIGHTBRACKET@
pattern KeyRightbracket :: Key
pattern KeyRightbracket = Key SDL.Scancode.SDL_SCANCODE_RIGHTBRACKET

-- | @SDL_SCANCODE_RSHIFT@
pattern KeyRshift :: Key
pattern KeyRshift = Key SDL.Scancode.SDL_SCANCODE_RSHIFT

-- | @SDL_SCANCODE_S@
pattern KeyS :: Key
pattern KeyS = Key SDL.Scancode.SDL_SCANCODE_S

-- | @SDL_SCANCODE_SCROLLLOCK@
pattern KeyScrolllock :: Key
pattern KeyScrolllock = Key SDL.Scancode.SDL_SCANCODE_SCROLLLOCK

-- | @SDL_SCANCODE_SELECT@
pattern KeySelect :: Key
pattern KeySelect = Key SDL.Scancode.SDL_SCANCODE_SELECT

-- | @SDL_SCANCODE_SEMICOLON@
pattern KeySemicolon :: Key
pattern KeySemicolon = Key SDL.Scancode.SDL_SCANCODE_SEMICOLON

-- | @SDL_SCANCODE_SEPARATOR@
pattern KeySeparator :: Key
pattern KeySeparator = Key SDL.Scancode.SDL_SCANCODE_SEPARATOR

-- | @SDL_SCANCODE_SLASH@
pattern KeySlash :: Key
pattern KeySlash = Key SDL.Scancode.SDL_SCANCODE_SLASH

-- | @SDL_SCANCODE_SLEEP@
pattern KeySleep :: Key
pattern KeySleep = Key SDL.Scancode.SDL_SCANCODE_SLEEP

-- | @SDL_SCANCODE_SOFTLEFT@
pattern KeySoftleft :: Key
pattern KeySoftleft = Key SDL.Scancode.SDL_SCANCODE_SOFTLEFT

-- | @SDL_SCANCODE_SOFTRIGHT@
pattern KeySoftright :: Key
pattern KeySoftright = Key SDL.Scancode.SDL_SCANCODE_SOFTRIGHT

-- | @SDL_SCANCODE_SPACE@
pattern KeySpace :: Key
pattern KeySpace = Key SDL.Scancode.SDL_SCANCODE_SPACE

-- | @SDL_SCANCODE_STOP@
pattern KeyStop :: Key
pattern KeyStop = Key SDL.Scancode.SDL_SCANCODE_STOP

-- | @SDL_SCANCODE_SYSREQ@
pattern KeySysreq :: Key
pattern KeySysreq = Key SDL.Scancode.SDL_SCANCODE_SYSREQ

-- | @SDL_SCANCODE_T@
pattern KeyT :: Key
pattern KeyT = Key SDL.Scancode.SDL_SCANCODE_T

-- | @SDL_SCANCODE_TAB@
pattern KeyTab :: Key
pattern KeyTab = Key SDL.Scancode.SDL_SCANCODE_TAB

-- | @SDL_SCANCODE_THOUSANDSSEPARATOR@
pattern KeyThousandsseparator :: Key
pattern KeyThousandsseparator = Key SDL.Scancode.SDL_SCANCODE_THOUSANDSSEPARATOR

-- | @SDL_SCANCODE_U@
pattern KeyU :: Key
pattern KeyU = Key SDL.Scancode.SDL_SCANCODE_U

-- | @SDL_SCANCODE_UNDO@
pattern KeyUndo :: Key
pattern KeyUndo = Key SDL.Scancode.SDL_SCANCODE_UNDO

-- | @SDL_SCANCODE_UNKNOWN@
pattern KeyUnknown :: Key
pattern KeyUnknown = Key SDL.Scancode.SDL_SCANCODE_UNKNOWN

-- | @SDL_SCANCODE_UP@
pattern KeyCursorUp :: Key
pattern KeyCursorUp = Key SDL.Scancode.SDL_SCANCODE_UP

-- | @SDL_SCANCODE_V@
pattern KeyV :: Key
pattern KeyV = Key SDL.Scancode.SDL_SCANCODE_V

-- | @SDL_SCANCODE_VOLUMEDOWN@
pattern KeyVolumedown :: Key
pattern KeyVolumedown = Key SDL.Scancode.SDL_SCANCODE_VOLUMEDOWN

-- | @SDL_SCANCODE_VOLUMEUP@
pattern KeyVolumeup :: Key
pattern KeyVolumeup = Key SDL.Scancode.SDL_SCANCODE_VOLUMEUP

-- | @SDL_SCANCODE_W@
pattern KeyW :: Key
pattern KeyW = Key SDL.Scancode.SDL_SCANCODE_W

-- | @SDL_SCANCODE_WAKE@
pattern KeyWake :: Key
pattern KeyWake = Key SDL.Scancode.SDL_SCANCODE_WAKE

-- | @SDL_SCANCODE_X@
pattern KeyX :: Key
pattern KeyX = Key SDL.Scancode.SDL_SCANCODE_X

-- | @SDL_SCANCODE_Y@
pattern KeyY :: Key
pattern KeyY = Key SDL.Scancode.SDL_SCANCODE_Y

-- | @SDL_SCANCODE_Z@
pattern KeyZ :: Key
pattern KeyZ = Key SDL.Scancode.SDL_SCANCODE_Z
