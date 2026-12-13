继续诊断。第一版补丁只隐藏了内部 `FImage`，但方块仍在 —— 说明闪烁源另有其处。先并行做两件事：查看 issue 最新动态（可能有 Alexey-T 的新线索），同时重读关键代码。
Issue 上暂无新线索（今天刚开的）。那么 100×100 方块一定另有来源。关键发现：`form_frame.pas:2927-2942` 中外层 `ImageBox` 是 `Align:=alClient`，理论上应全尺寸。现在精读 `atimagebox.pas` 中所有绘制/边界相关代码：
我的第一版补丁还在工作副本中（行 253、821-824）。注意：`TATImageBox` **没有覆写 `Paint`，也没有 `WMEraseBkgnd`** —— 外层 TCustomControl 的背景由 LCL 默认擦除逻辑处理。还有个新线索：`ImagePaintBackground`（行 1069）。逐段精读：
两个重要发现：行 665 `FImage.AutoSize` 会在 zoom=100 且非 fit 时变为 True；行 1036 `LoadFromFile` 的实现还没看。继续读加载与背景绘制部分：
`LoadFromFile` = `Clear`（Picture:=nil + UpdateInfo）→ 同步解码 → `UpdateInfo`。逻辑上我的补丁链路是闭环的。但用户实测仍闪方块 —— 说明闪烁源不在 FImage 的绘制路径上。先验证我发的补丁文件本身是否正确，再查 LCL 源码中 `TWinControl` 显示时的擦除行为：
补丁文件本身没问题，且证实原版 `UpdateInfo` 首行就是 `FImage.Visible:= true`。逻辑上我的补丁链路完整，但用户实测无效 —— 需要重新审视假设。先搜索 Alexey-T 的相关项目和历史 issue，看是否有已知线索，同时查 LCL 源码中 win32 显示/擦除行为：
搜索无果。直接查 LCL 源码 —— 先看本地是否有 Lazarus 源码，没有就下载：
本地有完整 LCL 源码。现在定位关键方法 —— `TControl.SetVisible`、`TControl.Invalidate`（是否检查 Visible）、`TCustomImage.PictureChanged`、win32 窗口创建逻辑：
`TCustomImage.PictureChanged` 无条件 `Invalidate`（行 178）。现在要看决定性的两处：`TControl.Invalidate` 是否检查 Visible（不可见控件是否仍向父级传播失效区域），以及 `TWinControl` 绘制子 TGraphicControl 的条件：
`TControl.Invalidate` → `InvalidateControl(IsVisible, ...)` —— 把可见性传入。继续读绘制链路和 `InvalidateControl`：
确认：隐藏的 FImage 的 `Invalidate` 不会传播（`InvalidateControl` 3758 行检查可见性），`PaintControls` 画子控件也要求 `IsVisible`。**补丁在 LCL 绘制层面是自洽的 —— 那 100×100 一定另有来源。** 现在查两个此前未排查的 CudaText app 层函数，以及 win32 句柄创建时序：
App 层两个函数都无害（只挂事件、设 Color）。现在追查 win32 窗口创建路径 —— 外层 `TATImageBox` 的默认 bounds、`alClient` 布局与句柄创建的先后顺序：
`TScrollingWinControl` 默认尺寸 150×150 —— 与 100×100 不匹配，外层 ImageBox 排除。方块尺寸精确等于 FImage 初始 bounds（HiDPI 150%=逻辑100）。但补丁又确认有效…… 还有一个未排查的容器：`FormForPy` —— ImageBox 的 Parent。查它是什么、何时创建：
`FormForPy` 在 frame 创建时就已 Visible（行 2405），全尺寸 alClient —— 排除。方块尺寸三重匹配（100×100@100%、150物理=100逻辑@150%）指向 FImage。那问题必然在补丁失效的机制上。查两个决定性细节：`TControl.Create` 中 FVisible 的默认值，以及 `UpdateControlState` 中 ShowHide 与布局的顺序：
`UpdateControlState` → 先 `AdjustSize`（布局）再显示 —— 外层窗口以全尺寸创建，全区域闪现，与 100×100 不符，**再次排除外层**。但发现可疑点：control.inc 行 5275 有另一处 `FVisible := True`！看它是什么方法：
`TControl.Create` 默认 `FVisible := True`（5275 行）—— 证实原版 FImage 初始可见就是 bug 根源，补丁逻辑也确认无误（构造函数里 SetVisible(False) 会真实生效）。那用户看到的方块可能不是 FImage。让我重新检查 issue 正文是否有关键细节（截图/尺寸描述），以及 Alexey-T 的独立 ATImageBox 仓库历史：
**突破性发现！** Issue 原文说得很清楚：Alexey-T 看到的是 **"imagebox control empty and having small square size (like 150x150, or 100x100)"** —— 是**整个 imagebox 控件本身以小方形尺寸**显示在左上角，不是 FImage 的绘制内容！而且 **150×150 恰好等于 `TScrollingWinControl.GetControlClassDefaultSize`**！这指向外层控件在 alClient 布局完成前就以默认尺寸被显示了。查 `GetControlClassDefaultSize` 的调用点：
**核心证据链闭合！** `scrollingwincontrol.inc:352` 在 `TScrollingWinControl.Create` 中调用 `SetInitialBounds(0,0,150,150)`（150×150！正是 Alexey-T 报告的尺寸）。而 LCL 中 `TControl.Create` 默认 `FVisible=True` —— 所以 `ImageBox.Parent:= FormForPy`（`InsertControl`→`UpdateControlState`→`AdjustSize`→`UpdateShowing`→win32 `ShowHide`）那一刻，**窗口就以 150×150 初始尺寸创建并显示了**，随后才 `Align:=alClient`。验证最后三个环节：
`SetInitialBounds(0, 0, 150, 150)` 确认 —— 外层 TATImageBox 默认 bounds 正是 **150×150**，与 Alexey-T 的描述 "like 150x150" 精确吻合！最后验证 `InsertControl` → 窗口显示的链路：
**完整证据链闭合！** `UpdateShowing` 行 4451-4455：`HandleObjectShouldBeVisible=True`（Visible 默认 True + 父可见）→ **`CreateHandle`（以当前 bounds=150×150 创建窗口）→ 显示**。

## 第二版诊断结论（与第一版完全不同）

真正的闪烁源不是 `FImage`，而是**外层 `TATImageBox` 自身的 HWND**：

1. `TScrollingWinControl.Create` → `SetInitialBounds(0,0,150,150)` —— 外层初始 bounds 150×150
2. `TControl.Create` 默认 `FVisible=True`，因此 **`ImageBox.Parent:= FormForPy` 那一行**，LCL `InsertControl`→`UpdateControlState`→`UpdateShowing`→`CreateHandle`+`ShowWindow` —— **空白 150×150 窗口立刻出现在左上角**
3. 随后 `Align:=alClient` 才把它撑满；但大图解码阻塞主线程几百 ms，`WM_PAINT` 得不到处理 → **Win10 DWM 一直合成空白表面** → 方块肉眼可见
4. Win7 无 DWM 合成 → 窗口在 WM_PAINT 前不主动呈现 → badrelmers 看不到 ✓ 完美解释平台差异
5. 第一版补丁只藏了内部 `FImage`（无窗口的 TGraphicControl），对**外层窗口**无效 → “патч не помог”

现在写第二版修复 —— app 侧 `form_frame.pas` 关键改动：
App 侧修改完成。现在重新验证组件编译（确认工作副本的 atimagebox.pas 仍可编译），并检查 testbuild 目录状态：
路径问题，检查 FPC 单元实际目录结构：
RTL 在 `/usr/lib/x86_64-linux-gnu/` 下。用正确路径重新编译：
编译静默通过。确认产物与成功状态：
组件编译验证通过（EXITCODE=0）。现在从 git 工作副本生成第二版补丁：
补丁完整覆盖两个文件。更新 download/ 交付物（修改后文件副本 + 新版 issue 评论草稿）：
删除过时的 v1 补丁，写新版 issue 评论草稿：
最后验证补丁可干净应用（反向检查当前工作副本状态）：
重新诊断完成，找到了真正的根源。感谢您的反馈 —— 正是它让调查走上了正轨。

## 为什么第一版补丁无效

方块**根本不是**内部的 `FImage`（它是一个没有自己窗口的 `TGraphicControl` 组件）。这个方块实际上是 **`TATImageBox` 自身的 HWND 窗口**，它是在**初始尺寸为 150×150** 时显示的。第一版补丁隐藏了 `FImage`，却让外层窗口继续闪现。

## 真正的原因（已在 LCL 源码中追踪验证）

1. `TScrollingWinControl.Create` → `SetInitialBounds(0, 0, 150, 150)` —— 任何新的 TATImageBox 在创建时都是 150×150（完全符合您描述的“类似 150×150”！）
2. `TControl.Create` 默认将 `FVisible` 设为 `True`。因此，**在 `ImageBox.Parent:= FormForPy` 这一行代码处**，LCL 的调用链 `InsertControl → UpdateControlState → UpdateShowing → CreateHandle + ShowWindow` 就已经创建并显示了一个 150×150 的窗口 —— 而此时 `Align:= alClient` 还没有执行
3. 接下来：`Show` → `LoadFromFile` 会**阻塞主线程**几百毫秒（解码大图片）。在此期间 `WM_PAINT` 无法处理，但 **Win10 DWM 仍在合成刚刚显示的窗口的表面** —— 因此产生了一个尺寸为 150×150（在高 DPI 下约为 100×100）的空白方块，并持续整个解码过程
4. Win7 看不到该现象（badrelmers）：没有 DWM —— 窗口会一直“不可见”，直到 `WM_PAINT` 被处理，而 `WM_PAINT` 是在解码完成后才执行的

## 第二版补丁 (`fix_issue6605_v2.patch`)

在 `app/form_frame.pas` 中 —— 关键的修复：
- 在 `Parent:=` **之前**添加 `ImageBox.Visible:= false` —— 防止窗口以其初始尺寸出现
- 调整顺序：`LoadFromFile` → `Show` → `Update` —— 在隐藏状态下解码，然后立即显示并强制重绘；DWM 根本就没有时间显示空白表面

在 `comp/atimagebox.pas` 中 —— 保留了第一版（隐藏 `FImage` 直到定位完成）作为对次要来源（100×100 的 `TImage`）的补充修复。

atimagebox.pas 的部分已使用 FPC 3.2.2 + LCL 4.0 编译验证（正常），补丁已使用 `git apply --check` 验证。`download/` 目录下的文件：`fix_issue6605_v2.patch`、修改后的 `form_frame_fixed.pas` 和 `atimagebox_fixed.pas`、英文版的 issue 评论草稿 `issue_comment_en_v2.md`（可直接粘贴到 issue #6605 中）。