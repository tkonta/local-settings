
-- ========================================
-- Hammerspoon 設定
-- ========================================

-- メニューバーにアイコンを表示
hs.menuIcon(true)

-- ========================================
-- ファイル保存時の自動リロード
-- ========================================

local configPath = os.getenv("HOME") .. "/.config/hammerspoon/"

configWatcher = hs.pathwatcher.new(configPath, function(files)
    hs.reload()
end)

configWatcher:start()

-- ========================================
-- F18 / F19 / F20 動作確認
-- ========================================


-- F18: TextSnapでOCR
hs.hotkey.bind({}, "F18", function()
    hs.eventtap.keyStroke({"cmd", "shift"}, "2")
end)




-- F19: Google翻訳（既存タブを再利用）
hs.hotkey.bind({}, "F19", function()
    local text = hs.pasteboard.getContents()

    if not text or text == "" then
        hs.alert.show("クリップボードが空です")
        return
    end

    -- 翻訳URLを作成
    local encoded = hs.http.encodeForQuery(text)
    local url = "https://translate.google.com/?sl=auto&tl=ja&text="
        .. encoded .. "&op=translate"

    -- Braveの既存タブを探して再利用
    local script = [[
        tell application "Brave Browser"
            set foundTab to false

            repeat with w in windows
                set i to 0
                repeat with t in tabs of w
                    set i to i + 1

                    if URL of t starts with "https://translate.google." then
                        set active tab index of w to i
                        set index of w to 1
                        set URL of t to "]] .. url .. [["
                        set foundTab to true
                        exit repeat
                    end if
                end repeat

                if foundTab then exit repeat
            end repeat

            if not foundTab then
                if (count of windows) = 0 then
                    make new window
                    set URL of active tab of front window to "]] .. url .. [["
                else
                    tell front window
                        make new tab with properties {URL:"]] .. url .. [["}
                    end tell
                end if
            end if

            activate
        end tell
    ]]

    local ok, result = hs.osascript.applescript(script)

    if not ok then
        hs.alert.show("Google翻訳の操作に失敗しました")
        print("F19 Error:", result)
    end
end)



-- F20: BraveのChatGPTにクリップボードを貼り付け
hs.hotkey.bind({}, "F20", function()
    local text = hs.pasteboard.getContents()

    if not text or text == "" then
        hs.alert.show("クリップボードが空です")
        return
    end

    -- 既存のChatGPTタブを検索
    local script = [[
        tell application "Brave Browser"
            set foundTab to false

            repeat with w in windows
                set i to 0
                repeat with t in tabs of w
                    set i to i + 1
                    if URL of t starts with "https://chatgpt.com/" then
                        set active tab index of w to i
                        set index of w to 1
                        set foundTab to true
                        exit repeat
                    end if
                end repeat
                if foundTab then exit repeat
            end repeat

            if not foundTab then
                if (count of windows) = 0 then
                    make new window
                end if
                tell front window
                    make new tab with properties {URL:"https://chatgpt.com/"}
                end tell
            end if

            activate
            return foundTab
        end tell
    ]]

    local ok, found = hs.osascript.applescript(script)

    if not ok then
        hs.alert.show("Braveの操作に失敗しました")
        return
    end

    -- 新規タブの場合は読み込みを待つ
    local delay = found and 0.3 or 2.0

    hs.timer.doAfter(delay, function()
        -- ChatGPT入力欄を検索してフォーカス
        local focusScript = [[
            tell application "Brave Browser"
                tell active tab of front window
                    execute javascript "
                        (function() {
                            const el = document.querySelector(
                                '#prompt-textarea, [data-testid=\"prompt-textarea\"], [contenteditable=\"true\"]'
                            );
                            if (!el) return 'NOT_FOUND';
                            el.focus();
                            return 'OK';
                        })();
                    "
                end tell
            end tell
        ]]

        local success, result =
            hs.osascript.applescript(focusScript)

        if not success then
            hs.alert.show("JavaScript実行エラー")
            print("F20 Error:", result)
            return
        end

        if result ~= "OK" then
            hs.alert.show("入力欄が見つかりません")
            print("F20 Result:", result)
            return
        end

        -- フォーカスが移った後に貼り付け
        hs.timer.doAfter(0.1, function()
            hs.eventtap.keyStroke({"cmd"}, "v")
        end)
    end)
end)

-- ========================================
-- 設定読み込み完了
-- ========================================

hs.alert.show("Hammerspoon Ready")
