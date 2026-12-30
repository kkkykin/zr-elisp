# zr-elisp

一组独立的 Emacs Lisp 工具包，需要 Emacs 31.1 及以上。
各模块按需加载，通过命令、hook 或 minor mode 启用功能。

## 目录

| 代码目录 | 内容 | 测试目录 |
| --- | --- | --- |
| 仓库根目录 | 编辑、文档阅读、词典、进程、网络、媒体和平台工具 | `test/` |
| [`org/`](org/README.md) | Org 编辑、Babel、Tangle、导出、链接、协议和 Org-srs | `org/test/` |
| [`erc/`](erc/README.md) | ERC 消息显示、汇总视图与 Speedbar、补全、链接、多行消息、回复和文件上传 | `erc/test/` |
| [`gnus/`](gnus/README.md) | Gnus 后端和本地 EPUB 阅读 | `gnus/test/` |
| [`scripts/`](scripts/) | 按模块存放的 PowerShell 等辅助脚本 | 随对应模块测试 |

## 加载

将仓库根目录加入 `load-path`，使用 Org、ERC 或 Gnus 模块时加入对应目录：

```elisp
(add-to-list 'load-path "/path/to/zr-elisp")
(add-to-list 'load-path "/path/to/zr-elisp/org")
(add-to-list 'load-path "/path/to/zr-elisp/erc")
(add-to-list 'load-path "/path/to/zr-elisp/gnus")

(use-package zr-comint
  :hook ((comint-mode . zr-comint-history-mode)
         (shell-mode . zr-comint-shell-setup)))
(use-package zr-org :hook (org-mode . zr-org-mode))
(use-package zr-org-babel :hook (org-mode . zr-org-babel-mode))
```

Minor mode 用参数 `-1` 关闭。路径、快捷键及站点配置由个人初始化文件设置。
各模块的配置与入口见对应文件的 Commentary 和 docstring；Org、ERC、Gnus 的详细说明见目录中的 README。
使用脚本的模块会按自身位置查找 `scripts/`；复制或安装时需一并保留该目录结构。
`zr-windows-powershell-program` 可指定 PowerShell 的名称或路径，默认自动查找；
`zr-windows-powershell-arguments` 可调整快捷方式注册和 TTS 共用的启动参数。

`M-x zr-window-follow-columns` 按 `fill-column` 将当前 buffer 分栏，并启用
Follow 连续显示。栏数按实际可显示的字符数计算，包含边缘、滚动条等占用的
空间；窗口较窄时保留单栏。已有分栏和其他 buffer 的窗口会保留，重复调用
不再拆分现有栏。`C-u M-x zr-window-follow-columns` 先占满 frame，再重新
计算栏数。无效的 `fill-column` 或分栏失败不会改变原有窗口布局。

`zr-window-arrange-follow-columns` 提供同样的布局操作，返回分栏窗口列表，
供其他模块复用；Follow 状态由调用方管理。

`zr-doc-view` 在 DocView 窗口中并排显示连续页，复用 DocView 的转换器、
PNG/SVG 缓存、文字搜索和书签。通过 `M-x zr-doc-view-open` 打开文档，
或在已有 DocView buffer 中执行 `M-x zr-doc-view-mode`：

```elisp
(use-package zr-doc-view
  :commands (zr-doc-view-open zr-doc-view-mode)
  :custom
  (zr-doc-view-visible-pages 2)
  (zr-doc-view-cover-single nil)
  (zr-doc-view-landscape-single t))
```

默认显示最多两页，各页按窗口宽高等比适配，具有相同显示高度。当前原始页码
是显示起点：N=3 时，`[2,3,4]` 按前进方向键变为 `[3,4,5]`，按
`SPC` 变为 `[5,6,7]`。右向左布局反转页面摆放和左右方向键，`SPC/DEL`
始终按文件原始顺序翻屏。封面或横页独占时截断显示范围，末尾显示剩余页面。
转换过程中，若仍无法确定翻屏目标，翻屏命令会提示等待页图就绪。方向键仍可逐页移动。

| 按键 | 操作 |
| --- | --- |
| `←/→` | 按阅读方向移动一个原始页 |
| `SPC/DEL`、`PageDown/PageUp` | 前后移动一个显示范围 |
| `1/2/v` | 单页、双页或指定最大页数 |
| `d` | 切换左右阅读方向 |
| `C/L` | 切换封面、横页独占 |
| `g` | 用 DocView 重新转换文档 |

`+/−/0`、`W/H/P` 继续使用 DocView 的缩放和窗口适配命令。
切换页数、阅读方向和窗口尺寸保留当前原始页码；同一 buffer 的布局选项共享，
每个窗口的页码和缩放独立。DocView 裁剪临时使用单页显示，清除裁剪后恢复多页。
转换沿用 DocView 默认流程，会继续转换全书。图形 Emacs 和转换器依赖也沿用
DocView 的配置；加载新包不会自动启用模式，关闭模式恢复原生显示及 buffer 设置。

其他阅读入口可调用 `(zr-doc-view-open file page)` 获取文档 buffer，
用 `zr-doc-view-goto-page` 定位，或用 `zr-doc-view-current-pages` 获取窗口
请求的原始页码范围。`zr-doc-view-page-count` 返回当前文档转换完成后的总页数，
转换未完成时返回 `nil`。启用模式前可设置两个 buffer-local hook：
`zr-doc-view-page-change-functions` 接收 `(window page)`，
`zr-doc-view-after-display-functions` 接收 `(window pages)`。后者只在完整显示
成功后触发，页码始终按文件顺序排列；加载失败及缩放、方向切换等重绘不会重复
报告。这些接口可供 nnopds 等入口同步页文章和已读标记。

`zr-shadowfile` 根据独立规则维护文件副本。目录规则保留相对路径，文件规则
固定映射一个文件，允许目标文件名不同。路径使用标准 Emacs 文件名，支持
Windows 盘符、UNC 路径以及 TRAMP 远程路径。例如将 Windows 的 `~/org/`
复制到 Koofr，忽略各层级的 `.git`：

```elisp
(require 'zr-tramp-webdav)
(require 'zr-shadowfile)
(setq zr-shadowfile-rules
      '((:source "~/org/"
         :destination "/webdavs:xxxx@app.koofr.net:/dav/Koofr/org/"
         :exclude "\\(?:\\`\\|/\\)\\.git\\(?:/\\|\\'\\)")))
(zr-shadowfile-mode 1)
```

规则根据源路径末尾的目录分隔符区分类型：`~/org/` 表示目录，
`~/notes.org` 表示文件，无需额外指定类型，也不要求配置时源路径已经存在。
目录规则的目标按目录处理；单文件规则的源和目标都填写完整文件名，
可与目录规则混用：

```elisp
(add-to-list 'zr-shadowfile-rules
             '(:source "~/notes.org"
               :destination "/webdavs:xxxx@app.koofr.net:/dav/Koofr/notes-backup.org"))
```

规则可用 `:encrypt` 将副本保存为 GPG 密文，源文件保持不变。需要安装 GnuPG，
通过 Emacs 自带的 EasyPG 加密。例如使用已导入的公钥：

```elisp
(add-to-list 'zr-shadowfile-rules
             '(:source "~/org/"
               :destination "/webdavs:xxxx@app.koofr.net:/dav/Koofr/encrypted-org/"
               :encrypt ("完整公钥指纹")
               :async 3))
```

`:encrypt` 默认省略或为 `nil`，按原始字节复制；非空字符串列表指定收件人公钥，
每个标识必须唯一匹配一把公钥，建议使用完整指纹。设为 `t` 时使用口令加密，
手动复制会询问并确认口令。可设置 `zr-shadowfile-passphrase-function`，由函数
接收源文件和目标文件名并返回口令，例如从 `auth-source` 读取；该函数不得询问。
自动复制不会弹出口令提示，没有口令提供函数时保留待办，之后可手动复制。
规则和持久化状态不保存口令。

目录规则为目标文件名追加 `.gpg`，例如 `nested/notes.org` 保存到
`nested/notes.org.gpg`；单文件规则严格使用指定的目标名，建议填写
`notes.org.gpg`。可以直接在 Emacs 中打开 `.gpg` 副本解密，也可使用 GnuPG。
加密读取磁盘上已保存的字节，支持二进制文件；目录结构和文件名仍可见。
已有加密源文件也按其磁盘字节处理，未设置 `:encrypt` 时直接复制原密文。

加密过程同步执行，本地源生成密文快照后仍可后台上传到 WebDAV；远程源先同步
读取并加密，再复制。完成、失败或取消后清理密文快照。加密失败不覆盖目标，
保留待办供重试。冲突检测和覆盖前备份照常生效，备份保存旧目标的原始字节，
不再次加密。改变收件人或启停加密后，下次扫描会重新加入未变化的源文件。

首次执行 `M-x zr-shadowfile-queue-directory RET ~/org/ RET`，再用
`C-x 4 s` 或 `zr-shadowfile-copy-files` 复制；`C-u C-x 4 s` 执行所有待复制项，
不再询问。以后重新扫描目录时，会比较源文件的修改时间和大小，只将新增或
变化的文件入队；外部移入的文件即使保留旧修改时间，也会按新路径入队。
成功记录按源路径和目标路径分别保存，增加目标后会为该目标重新复制。
`C-u M-x zr-shadowfile-queue-directory` 强制将所有符合规则的文件入队，
可用于修复被外部修改或删除的目标副本。扫描不查询目标，也不校验文件内容；
大小和修改时间都保持不变的内容修改需要强制复制。首次没有成功记录时需
复制一次建立记录。远端源的异步复制不额外同步查询元数据，后续扫描保守
重新入队；本地源上传到 WebDAV 可以正常增量扫描。

规则可选的 `:queue-on-enable t` 会在启用模式时扫描该规则的源文件或目录，
增量加入队列，仍需执行复制命令；默认省略或设为 `nil` 时不扫描。
只扫描开启该选项的规则，其他目标不会因此入队。扫描不可用的源路径时报告
错误并继续启用；为远程源开启该选项会尝试连接远端。
随后在 Emacs 中保存目录内的文件会自动入队。规则可选的 `:include`
匹配文件相对路径，例如 `"\\.org\\'"`；`:exclude` 匹配相对路径及其父目录，
因此排除目录后，该规则也会排除其后代文件；其他规则仍可选取其中的文件。
文件规则的过滤匹配源文件名。多个规则可映射到不同目标，各自应用过滤条件。

多个设备写入同一目标时，可用 `:conflict ask` 启用冲突检测，并设置覆盖前备份：

```elisp
(add-to-list 'zr-shadowfile-rules
             '(:source "~/notes.org"
               :destination "/webdavs:xxxx@app.koofr.net:/dav/Koofr/notes.org"
               :conflict ask
               :backup (:dir "_backup" :limit 10 :within "1w")))
```

`:conflict` 默认是 `overwrite`，允许覆盖目标。设为 `ask` 时，复制前比较目标与
本机上次成功写入的版本；首次遇到已有且内容不同的目标、目标被修改或已知目标
被删除时，手动复制会询问，自动复制会提示并保留待办，之后手动处理。
`zr-shadowfile-noquery` 和复制命令的前缀参数只跳过普通复制确认，仍需确认冲突。
目标内容与本次保存的字节相同时跳过传输并建立版本记录。本地目标比较内容摘要；
WebDAV 使用内容摘要及强 ETag，并通过条件请求保护实际写入。服务器只提供
Last-Modified 时使用时间条件；没有写入验证信息时，`ask` 策略保留待办。
本地及其他 TRAMP 目标在覆盖前重新检查内容，其他程序在最后检查后仍可能写入。
目录扫描继续只检查源文件，冲突检查发生在复制时。

`:backup` 可省略或设为 `nil`。启用时必须提供非空 `:dir`，并至少设置 `:limit`
或 `:within` 中的一项。相对目录以目录规则的 `:destination` 根目录为基准，
单文件规则则以目标文件所在目录为基准；绝对目录使用标准 Emacs 文件名，
远程备份目录可填写完整 TRAMP 路径，也可以指定绝对本地目录保存远端旧版本。
备份目录保留目标的相对路径，并以目标文件名作为版本目录：

```text
destination/note.org       → destination/_backup/note.org/20261214T113015.123456Z.org
destination/notes/1.org    → destination/_backup/notes/1.org/20261214T113015.123456Z.org
```

版本文件名使用 UTC 时间戳，精确到微秒，并保留目标的扩展名；无扩展名的目标
使用纯时间戳。同一文件连续备份时，时间戳保持递增。各目标使用独立版本目录；
多个目标根目录共用绝对备份位置时，应分别设置目录，避免相同相对路径重叠。
备份保存被覆盖目标的原始字节，首次创建目标或跳过相同内容时不备份；备份失败
会停止覆盖并保留待办。

`:limit` 是每个目标文件保留的正整数版本数；`:within` 是正数加时间单位，支持
`s`、`m`、`h`、`d`、`w`，例如 `"12h"`、`"1w"`。两项同时配置时保留并集：
上例至少保留最近 10 份，并保留最近 1 周内的全部备份，所以可能超过 10 份。
复制成功后清理超出保留范围的备份；清理失败会提示，但已成功复制的任务会完成。
清理只列出该文件版本目录中的备份，扫描忽略备份文件。版本目录在首次实际
备份时创建，并复用 WebDAV 目录缓存。本地与 WebDAV 的备份均支持；备份到
其他 TRAMP 方法时使用同步复制。待办保存已解析的备份位置，恢复时不依赖当前规则。

默认手动执行同步复制，规则中的 `:async` 可单独控制各个目标：

| `:async` | 行为 |
| --- | --- |
| 省略或 `nil` | 保存后入队，手动执行同步复制 |
| `t` | 保存后入队，手动执行后台复制 |
| 正数，可为小数 | 最后一次成功保存后等待指定秒数，自动复制 |
| `0` | 成功保存后立即启动自动复制 |

例如在规则中加 `:async 3`，会在停止保存 3 秒后同步；等待期间再次保存会
重新计时。自动复制不逐次询问，只处理已到期的任务；手动复制和退出复制会
跳过剩余延迟。手动入队已有文件仍需执行复制命令。后台传输支持本地与 WebDAV
之间以及 WebDAV 之间的复制，其他路径使用同步文件接口。

`M-x zr-shadowfile-wait` 可等待当前批次，等待时按 `C-g` 会停止批次并保留
未完成任务。后台上传使用已保存字节的快照，传输期间再次保存会保留新任务，
数值规则的新版本继续按保存时间延迟。程序调用 `zr-shadowfile-copy-files`
返回批次，可传给 `zr-shadowfile-wait` 获取成功复制数。

规则可设置 `:project-only t`，仅将 `project-files` 返回的项目文件入队。
Git 项目默认包含已跟踪文件和未被忽略的未跟踪文件，列表中没有 `.git` 元数据；
文件列表遵循 `project-vc-include-untracked`、`project-vc-ignores` 等项目设置。
项目外的文件会跳过；未设置或设为 `nil` 时不限制项目归属。此选项可与
`:include`、`:exclude` 组合，也适用于单文件规则；保存或手动入队时重新获取
项目文件列表。扫描项目外的上层目录时会发现其中的项目；只适用项目规则时直接使用
项目文件列表，无需遍历 `.git` 目录，同一次扫描中复用各项目的列表。

只选一个文件时，用 `M-x zr-shadowfile-queue-file` 按规则强制入队，即使该版本
已经成功复制；加前缀参数
`C-u` 可指定一次性目标文件名，无需配置规则。随后用 `C-x 4 s` 执行复制。
保存已配置的源文件也会自动入队，文件规则和目录规则共享去重、持久化与重试。

复制会创建目标父目录，并保留磁盘上已保存的字节；失败或跳过的任务自动保存
到 `multisession`，执行中的任务也保留到成功确认。待办与成功复制记录一起写回，
使用 `zr-shadowfile` 包名和本机 `system-name` 作为存储键，遵循
`multisession-storage` 与 `multisession-directory` 设置；存储目录必须在本机。
Windows 的主机名统一使用小写。启用时固定状态和锁所用的主机名，避免网络库
加载前后 `system-name` 的大小写变化导致退出时无法释放锁。
同一份状态只允许一个 Emacs 写入，停用或退出时释放锁。将
`zr-shadowfile-persist-state` 设为 `nil` 可只保存在内存中；未加载 init 文件时，
multisession 也只使用内存。扫描跳过自己的 multisession 存储目录。
待办保存具体路径、`:async`、`:encrypt`、`:conflict`、`:backup` 设置、延迟截止时间和源文件版本，下次启用模式时
恢复剩余倒计时。重复扫描未变化的待办不会更新任务版本或重置其计时器。
自动复制失败后留在队列中，可手动重试；再次保存会重新安排复制。
本地源在复制期间被外部修改时，也会保留新版本的待办；数值 `:async` 规则
从发现变化时重新计时，手动批次继续复制新版本。
已入队任务保留解析后的路径和复制策略；再次保存或入队时，按匹配规则
更新该任务的策略。规则改动不会改写既有任务的目标路径；
用 `zr-shadowfile-cancel` 选择取消，加前缀参数可取消全部任务及其计时器。
规则放在个人配置或通过 Custom 保存。
源文件移动或删除后，启用模式时会清理不存在的本地源记录，不检查远端，也
保留检查失败的记录；复制时继续清理不存在的源任务。移动后的文件再次保存、
手动扫描，或通过 `:queue-on-enable t` 扫描即可按当前规则复制。

默认复制前询问，`zr-shadowfile-noquery` 可关闭询问；默认退出 Emacs 时也
询问复制，并等待后台批次。`zr-shadowfile-exit-timeout` 限制退出时等待后台复制的总时间，
默认 60 秒；失败、跳过或超时后仍有任务，会再询问是否退出，拒绝则继续使用
Emacs，`C-g` 可中止等待和退出。`zr-shadowfile-copy-on-exit` 设为 nil 时，
退出直接停止后台复制并保存待办。直接调用 `kill-emacs` 也会停止并保存任务，
复制确认与等待通过 `kill-emacs-query-functions` 在正常退出前完成。
加载库不自动启用，关闭模式停止后台复制并撤销 hook 和快捷键。
扫描跳过符号链接，源文件删除不会删除
目标副本，复制覆盖目标文件。Koofr 用户名和 WebDAV 凭据由个人配置及
`auth-source` 提供。后台复制使用已配置或当前会话已输入的凭据，不在完成回调中
询问密码；可先配置 `auth-source`，或同步访问目标一次取得会话凭据。

HTTP 客户端请求统一使用 `zr-http`，需要本机安装 curl。内置默认、全局
`zr-http-default-options`、包级 `*-http-options`、单次请求参数依次合并。
同一个键取后面的值，显式 `nil` 也参与覆盖。`zr-http-default-options`
可以是 plist，也可以是接收 HTTP(S) URL 并返回 plist 的函数。
函数返回 `nil` 时使用其他层的选项。

```elisp
(setq zr-http-default-options
      '(:timeout 30 :proxy inherit
        :headers (("User-Agent" . "zr-elisp"))))
;; inherit 使用 curl 的代理环境变量；nil 直连；明确代理忽略 no_proxy。
(setq zr-mpv-http-options '(:timeout 10))
(setq zr-upload-http-options
      '(:timeout 120 :proxy "http://127.0.0.1:7890"))
(setq zr-tramp-webdav-http-options
      (lambda (file)
        (when (string-match-p "example.org" file)
          '(:curl-arguments ("--ipv4")))))

(zr-http-request-sync "https://example.org/api"
                      :method "POST"
                      :headers '(("Content-Type" . "application/json"))
                      :body (encode-coding-string (json-serialize '(:query "中文"))
                                                  'utf-8 t))
```

包级配置包括 `zr-mpv-http-options`、`zr-rclone-http-options`、
`zr-tramp-rcrc-http-options`、`zr-tramp-webdav-http-options`、
`zr-ffmpeg-http-options`、`zr-erc-link-http-options`、
`zr-upload-http-options` 和 `nnopds-http-options`。
`:headers` 按名称忽略大小写合并。字段值为 `nil` 时删除继承字段，
`:headers nil` 清空继承的 headers。`:curl-arguments` 则整体覆盖。curl 程序路径用
`:curl-program` 配置。额外参数用于代理、证书、协议版本等传输设置；
请求方法、body、上传和输出使用结构化选项。

`zr-http-request` 返回可用 `zr-http-cancel` 取消的请求对象，`:callback`
接收 `(response error)`，只调用一次。响应包含 `:status`、`:headers`、
`:url` 和字节串 `:body`；使用 `:output-file` 时返回 `:file`，下载直接
写入临时文件，完整收到响应后替换目标，传输失败或取消保留原目标。
HTTP 4xx/5xx 也作为响应返回，由业务代码判断；重定向及认证来源由各包
处理。`:upload-file` 支持文件请求体，`:form` 支持普通字段和文件字段，
`:max-bytes` 限制实际接收的响应体大小。详细选项见 `zr-http-default-options`。
加载库不会改变 Emacs 的 URL 配置或进程环境。本轮只实现 curl 后端。

`zr-terminal` 提供公共 OSC 编码、发送和 OSC 9/777 通知，`zr-wezterm` 负责
`ZRTransport` JSON 分块传输。发送接口默认使用当前终端 frame，也可传入明确的
frame，适合 daemon 的多个终端连接。目标必须是存活的终端 frame。

在支持 OSC 9 或 OSC 777 notify 扩展的终端（如 WezTerm）中，可以直接发送通知，
或显式配置 `zr-notify` 使用终端通知后端：

```elisp
(require 'zr-terminal)
(zr-terminal-notify "Emacs" "任务完成")
(zr-terminal-notify "" "任务完成") ; title 为空字符串时使用 OSC 9

(use-package zr-notify
  :custom (zr-notify-function #'zr-notify-terminal))
;; (zr-notify-send "Emacs" "任务完成" :frame terminal-frame)
```

通知文本里的控制字符会替换为空格，OSC 777 还会替换分号。
终端通知后端仅使用 `:frame` 选项，
不提供通知 ID、超时、优先级或操作按钮；没有有效的目标终端 frame 时跳过通知，
并在每个 Emacs 会话中提示一次。图形界面可将 `zr-notify-function` 设为 nil，
使用平台默认通知后端。
加载库时不会自动更换通知后端。

启用 `zr-notify-mode` 后，调用 `notifications-notify` 的包也会使用
`zr-notify` 后端。Android、Windows 默认使用原生通知；其他平台未设置
`zr-notify-function` 时保留原来的 D-Bus 通知。以 Android、Windows 和
SSH Linux 共用配置为例：

```elisp
(use-package zr-notify
  :config
  (setq zr-notify-function
        (pcase system-type
          ((or 'android 'windows-nt) nil)
          ('gnu/linux
           (if (getenv "TERMUX_VERSION")
               #'zr-termux-notify
             #'zr-notify-terminal))))
  (zr-notify-mode 1))

(with-eval-after-load 'erc
  (add-to-list 'erc-modules 'match)
  (add-to-list 'erc-modules 'notifications)
  (erc-update-modules))
```

ERC 的 `notifications` 模块负责检测提及、私聊及通知过滤。
Android 原生 ERC 已直接调用 Android 通知 API；Windows 和 SSH Linux
通过全局适配转发。关闭 `zr-notify-mode` 即可恢复 `notifications-notify`。
Termux 后端不会转发此接口的操作按钮和 Lisp 回调，因为 Termux 的操作
接口接受 shell 命令，语义不同。

Windows 每个 frame 只保留一条活动托盘通知，发送新通知前会关闭旧通知。
正数 `:timeout` 会在指定毫秒数后关闭通知；超时、替换和删除 frame 时的
关闭操作都使用创建通知的 frame。Windows 原生后端不支持操作按钮和 Lisp 回调。

`zr-notify-send` 在 Android 原生后端接受 `:group`，默认按 urgency 使用
`Emacs (normal)` 等分类；显式传入的 group 会保留。Android 会记住分类的
重要性，建议同一个分类使用固定的 urgency。

ERC 可额外启用 [zr-notifications](erc/README.md#notifications)，识别含 `/`
或中文的 RELAYMSG 发送者、过滤自己的回显，并按 channel、nick、网络、正文
或标签配置 `:notify`、`:urgency`、Android `:group` 和 `:replaces-id`。
默认每个会话 buffer 保存自己的通知 ID，Android 分类包含网络、会话及 urgency。

Windows 上执行 `M-x zr-windows-register-emacs-shortcut`，可创建或修复当前用户
开始菜单中的 `Emacs.lnk`，并将通知应用标识设置为 `GNU.Emacs`。已有快捷方式
保留目标和启动参数；也可通过 Lisp 调用传入其他 `.lnk` 路径。

## 文件上传

`zr-upload` 可独立上传本地文件，支持后端回退、最低保留时间、取消和临时文件清理。
`M-x zr-upload-file` 选择文件并异步上传，成功后把 URL 放入 kill ring；
加前缀参数可选择后端。加载库不依赖 ERC，也不向当前 buffer 插入文本。

```elisp
(require 'zr-upload)
(setq zr-upload-expiry-hours 24)
(setq zr-upload-http-options '(:timeout 120))

;; 上传完成后复制 URL；原文件保留。
(zr-upload-file "/tmp/attachment.png")
;; 接管临时文件，完成、失败、取消或启动错误时删除它。
(zr-upload-file "/tmp/disposable.png" :temporary t)
;; 显式选择后端，并保留任务用于取消或查询结果。
(setq my-upload-job (zr-upload-file "/tmp/attachment.png" :backend 'tempfile))
(zr-upload-cancel my-upload-job)
```

`:callback` 接收 `(URL nil)` 或 `(nil ERROR-STRING)`，取消也只通知一次。
回调可能在调用返回前执行。任务提供 `zr-upload-job-done`、`zr-upload-job-url`
和 `zr-upload-job-error`；后端失败记录可用 `zr-upload-job-errors` 查看。
上传开始时捕获后端函数、保留时间和 HTTP 配置。原 buffer 关闭后上传继续，
后台会使用临时 buffer；需要随编辑器关闭取消时，由调用方保留任务并取消它。

Org 可以使用回调在原来的位置插入链接。这里用 marker 跟踪异步上传期间的编辑，
原 buffer 关闭时把 URL 放入 kill ring：

```elisp
(let ((position (copy-marker (point) t)))
  (zr-upload-file
   "/tmp/attachment.png"
   :callback
   (lambda (url error)
     (unwind-protect
         (if error
             (message "上传失败：%s" error)
           (if-let* ((buffer (marker-buffer position)) ((buffer-live-p buffer)))
               (with-current-buffer buffer
                 (save-excursion
                   (goto-char position)
                   (insert (org-link-make-string url "附件"))))
             (kill-new url)))
       (set-marker position nil)))))
```

`zr-upload-backend-rules` 按 MIME 类型选择后端顺序，默认是
`((".*" litterbox tempfile tmp0 beacon))`。第一条匹配规则生效，末尾的 `".*"`
处理剩余类型；没有匹配规则会在上传前报错。图片类型通过文件内容识别，其他类型
按文件名判断。每个后端只尝试一次，超时、HTTP 错误、无效响应等会继续尝试下一个。
所有后端失败时回调收到各后端的原因。上传需要本机 curl。

| Backend | API limit per file/request | Retention | Shared link |
| --- | --- | --- | --- |
| `litterbox` | — | 1, 12, 24 or 72 hours | Direct file |
| [`beacon`](https://beacon.host/file-upload-api) | 4 MB per anonymous request | 24 hours | Direct file |
| [`tempfile`](https://tempfile.org/api) | 100 MB per file | 1, 6, 24 or 48 hours | Direct image or GET download |
| [`tmp0`](https://tmp0.cc/blog/the-api-written-down) | 2 GB per file | Images: up to 30 days; other GET links: up to 7 days | Direct image or signed GET download |

内置后端均可匿名上传，`zr-upload-expiry-hours` 默认 1 小时，向上取整到后端
支持的最短时长。后端不能满足时会在上传前失败，转而尝试下一项。TempFile 和 tmp0
对支持的图片返回直接预览 URL；其他文件返回可 GET 下载的链接。tmp0 的其他文件
经过上传和签名两次请求，签名没有 IP 绑定或一次性限制，最长 168 小时。
取消会覆盖两次请求。tmp0 可能移除图片元数据，存储字节可能与原文件不同。

`zr-upload-backends` 是后端名称与函数的 alist。新增后端函数接收本地 FILE 和
CALLBACK，返回无参数的取消函数；成功调用 `(funcall CALLBACK URL nil)`，
失败调用 `(funcall CALLBACK nil ERROR-STRING)`。URL 必须是直接返回文件内容的
HTTP(S) GET 地址。后端允许同步回调。

```elisp
(add-to-list 'zr-upload-backends '(my-host . my-upload-function))
(setq zr-upload-backend-rules '((".*" my-host litterbox)))
```

ERC 的文件路径插入、剪贴板上传和链接文本格式化统一由
[`zr-erc-media`](erc/README.md#file-paths) 提供。

## 验证

```sh
make test
make check-parens
make byte-compile
make clean

make test TEST_FILE='$(wildcard org/test/*-test.el)'
make check-parens byte-compile FILE='$(wildcard org/*.el)'
```

Makefile 自动发现根目录、`org/`、`erc/`、`gnus/` 下的业务文件和对应测试，
并将 `test/` 加入测试加载路径，供各测试复用公共辅助宏。
跨模块加载与生命周期检查位于 `test/zr-module-loading-test.el`。
集成测试使用临时目录和本机服务；涉及 Org-srs 的测试在未安装该包时跳过。
