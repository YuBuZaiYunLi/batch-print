;;; ============================================================
;;;  多份打印工具.lsp   v7（内部优化版，功能与 v6 一致）
;;;  适用：AutoCAD 2007 及以上（中文版）
;;;
;;;  加载：APPLOAD 选本文件，或直接拖进绘图区
;;;  永久加载：APPLOAD -> 启动组(内容) -> 添加本文件
;;;
;;;  v7 只做内部优化，界面与出图行为不变：
;;;   1. CMDECHO 改为"进入时保存、退出时还原"，不再永久改动用户设置
;;;      并加统一错误出口，异常中断也能还原
;;;   2. 临时 DCL 用固定路径复用，用完即删，不再在临时目录留垃圾
;;;   3. 列表构建由 append(O(n^2)) 改为 cons+reverse，图框几十个时不卡
;;;   4. 空值防护：打印机、输出目录为空时自动回退，不再直接报错
;;;   5. 消除重复出图：PDFN 原来会先试打一份再循环，等于多打一份
;;;   6. 合并重复逻辑（dp:plot-n），删除无用函数，注释与分组重排
;;;
;;;  命令：
;;;    PP      弹出选择界面（推荐）
;;;    PRN     当前布局打 N 份（命令行）
;;;    PRW     多图框逐个打（命令行）
;;;    PDFN    当前布局出 N 份 PDF
;;;    PDFALL  全部布局导出 PDF
;;;
;;;  彩色/黑白：彩色=acad.ctb，黑白=monochrome.ctb，也可选本院自定义 CTB
;;; ============================================================

(vl-load-com)

;; ============================================================
;;  0. 运行状态：保存 / 还原
;; ============================================================
(defun dp:on ()
  (setq *dp:cmd* (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (setq *dp:olderr* *error*)
  (setq *error* dp:errap)
)

(defun dp:off ()
  (setvar "CMDECHO" (if *dp:cmd* *dp:cmd* 1))
  (if *dp:olderr* (setq *error* *dp:olderr*))
  (setq *dp:olderr* nil)
)

;; 异常（如按 Esc 中断）时也要还原 CMDECHO 与 *error*
(defun dp:errap (msg)
  (dp:off)
  (if msg (princ (strcat "\n[中断] " msg)))
  (princ)
)

;; 统一错误出口：异常中断时也要还原状态
(defun dp:err (msg)
  (dp:off)
  (princ (strcat "\n[中断] " msg))
  (princ)
)

;; ============================================================
;;  1. 基础工具
;; ============================================================
;; 目录规范化：空则取图形目录，再空则用当前目录，并补结尾反斜杠
(defun dp:fixdir (d)
  (if (dp:blank d) (setq d (getvar "DWGPREFIX")))
  (if (dp:blank d) (setq d "."))
  (if (/= (substr d (strlen d) 1) "\\")
    (setq d (strcat d "\\"))
  )
  d
)

(defun dp:activelayout ()
  (vla-get-ActiveLayout (vla-get-ActiveDocument (vlax-get-acad-object)))
)

(defun dp:prefs-files ()
  (vla-get-Files (vla-get-Preferences (vlax-get-acad-object)))
)

(defun dp:dir-of (propname / r)
  (setq r (vl-catch-all-apply 'vlax-get-property (list (dp:prefs-files) propname)))
  (if (vl-catch-all-error-p r) "" r)
)

(defun dp:pad2 (i)
  (if (< i 10) (strcat "0" (itoa i)) (itoa i))
)

;; 去重，保持首次出现的顺序（cons + reverse，避免 append 的 O(n^2)）
(defun dp:uniq (lst / out)
  (foreach x lst
    (if (not (member x out)) (setq out (cons x out)))
  )
  (reverse out)
)

;; 字符串是否为空（nil 也算空）
(defun dp:blank (s)
  (or (null s) (= s ""))
)

;; ============================================================
;;  2. 打印机侦测
;; ============================================================
;; Windows 默认打印机名：HKCU 的 Device 值形如 "HP5200,winspool,Ne01:"
(defun dp:def-printer (/ s p)
  (setq s (vl-catch-all-apply 'vl-registry-read
             (list "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Windows"
                   "Device")))
  (if (vl-catch-all-error-p s) (setq s nil))
  (if (and s (setq p (vl-string-search "," s)))
    (setq s (substr s 1 p))
  )
  s
)

;; 本机已安装/已连接的打印机（注册表子键名即打印机名），滤掉不能用作出图的虚拟项
(defun dp:sys-printers (/ key r lst)
  (setq key "HKEY_LOCAL_MACHINE\\SYSTEM\\CurrentControlSet\\Control\\Print\\Printers")
  (setq r (vl-catch-all-apply 'vl-registry-descendents (list key)))
  (setq lst (if (vl-catch-all-error-p r) nil r))
  (vl-remove-if
    '(lambda (x / u)
       (setq u (strcase x))
       (or (= u "FAX")
           (vl-string-search "ONENOTE" u)
           (vl-string-search "XPS" u)
       )
     )
    lst
  )
)

;; PrinterConfigPath 目录下的 .pc3 绘图仪（保留扩展名）
(defun dp:pc3-list (/ d)
  (setq d (dp:dir-of "PrinterConfigPath"))
  (if (dp:blank d) nil (vl-directory-files d "*.pc3" 1))
)

;; 设备列表：默认打印机置顶 -> 其它本机打印机 -> .pc3 -> 保底 PDF 驱动
(defun dp:dev-list (/ sys lst)
  (setq sys (dp:sys-printers))
  (setq lst (dp:def-printer))
  (if (and lst (member lst sys))
    (setq sys (cons lst (vl-remove lst sys)))
  )
  (setq lst (dp:uniq (append sys (dp:pc3-list))))
  (if (not (member "DWG To PDF.pc3" lst))
    (setq lst (append lst (list "DWG To PDF.pc3")))
  )
  lst
)

;; 样式表：前 3 项为固定语义，其后为目录内自定义 CTB
(defun dp:ctb-list (/ d lst)
  (setq d (dp:dir-of "PrinterStyleSheetPath"))
  (setq lst (if (dp:blank d) nil (vl-directory-files d "*.ctb" 1)))
  (setq lst (vl-remove "acad.ctb" (vl-remove "monochrome.ctb" lst)))
  (setq *dp:ctbl* (append (list "彩色（保留对象颜色）"
                                "黑白（全黑出图）"
                                "不使用打印样式表")
                          lst))
  (setq *dp:ctbv* (append (list "acad.ctb" "monochrome.ctb" ".") lst))
  *dp:ctbl*
)

;; 比例：显示文本与传给 -PLOT 的值一一对应，末项用 "?" 表示取自定义框
(defun dp:sc-list ()
  (setq *dp:scl* (list "F 布满图纸" "1:1" "1:20" "1:50" "1:100"
                       "1:200" "1:500" "1:1000" "自定义"))
  (setq *dp:scv* (list "F" "1:1" "1:20" "1:50" "1:100"
                       "1:200" "1:500" "1:1000" "?"))
  *dp:scl*
)

;; ============================================================
;;  3. 对话框（运行期生成临时 DCL，单文件分发）
;; ============================================================
(defun dp:dcl-lines ()
  (list
    "dp_plot : dialog { label = \"多份 / 批量打印\";"
    "  : boxed_radio_row { label = \"打印方式\";"
    "    : radio_button { label = \"当前布局，打 N 份\"; key = \"m1\"; }"
    "    : radio_button { label = \"框选多个图框，逐个打\"; key = \"m2\"; }"
    "    : radio_button { label = \"全部布局导出 PDF\"; key = \"m3\"; }"
    "  }"
    "  : row {"
    "    : popup_list { label = \"打印机（自动读取本机）\"; key = \"dev\"; edit_width = 34; }"
    "    : button { label = \"刷新\"; key = \"refr\"; width = 7; fixed_width = true; }"
    "    : button { label = \"填入\"; key = \"copy\"; width = 7; fixed_width = true; }"
    "  }"
    "  : edit_box { label = \"或手输打印机名\"; key = \"dev2\"; edit_width = 40; }"
    "  : text { label = \"选中的打印机可点填入，再补共享机前缀；手输框有值时段以手输为准\"; }"
    "  : row {"
    "    : edit_box { label = \"图纸尺寸\"; key = \"pap\"; edit_width = 14; }"
    "    : popup_list { label = \"比例\"; key = \"sc\"; edit_width = 12; }"
    "    : popup_list { label = \"方向\"; key = \"ori\"; edit_width = 6; }"
    "  }"
    "  : edit_box { label = \"自定义比例（比例选自定义时生效）\"; key = \"sc2\"; edit_width = 10; }"
    "  : row {"
    "    : edit_box { label = \"份数\"; key = \"num\"; edit_width = 4; }"
    "    : popup_list { label = \"颜色 / 样式\"; key = \"ctb\"; edit_width = 24; }"
    "  }"
    "  : row {"
    "    : popup_list { label = \"输出\"; key = \"outp\"; edit_width = 12; }"
    "    : edit_box { label = \"PDF 目录\"; key = \"dir\"; edit_width = 30; }"
    "  }"
    "  : text { label = \"尺寸须与驱动名称一致，如 A3 或 ISO A3 (420.00 x 297.00 MM)\"; }"
    "  spacer;"
    "  ok_cancel;"
    "}"
  )
)

(defun dp:write-lines (path lines / f)
  (setq f (open path "w"))
  (if f
    (progn
      (foreach l lines (write-line l f))
      (close f)
      path
    )
    nil
  )
)

;; 临时 DCL 固定路径、每次覆盖写，用完由 dp:del-dcl 清理
(defun dp:load-dcl (/ p id)
  (setq p (strcat (getvar "TEMPPREFIX") "dpplot_v7.dcl"))
  (if (dp:write-lines p (dp:dcl-lines))
    (progn
      (setq id (load_dialog p))
      (if (< id 0) (progn (vl-file-delete p) nil) (progn (setq *dp:dcl* p) id))
    )
    nil
  )
)

(defun dp:del-dcl ()
  (if (and *dp:dcl* (findfile *dp:dcl*))
    (vl-file-delete *dp:dcl*)
  )
  (setq *dp:dcl* nil)
)

;; ============================================================
;;  4. 对话框回调
;; ============================================================
(defun dp:pick (k)
  (setq *dp:mode* k)
  (set_tile "m1" (if (= k "m1") "1" "0"))
  (set_tile "m2" (if (= k "m2") "1" "0"))
  (set_tile "m3" (if (= k "m3") "1" "0"))
)

(defun dp:accept ()
  (setq *dp:res* (list *dp:mode*
                       (get_tile "dev") (get_tile "dev2")
                       (get_tile "pap") (get_tile "sc") (get_tile "sc2")
                       (get_tile "num") (get_tile "ctb") (get_tile "ori")
                       (get_tile "outp") (get_tile "dir")))
  (done_dialog 1)
)

(defun dp:fill (key lst sel / i)
  (start_list key)
  (foreach x lst (add_list x))
  (end_list)
  (if sel (set_tile key (itoa sel)))
)

;; "填入"：下拉选中项复制到手输框，便于补前缀后编辑
(defun dp:movedev (/ i v)
  (setq i (atoi (get_tile "dev")))
  (setq v (nth i *dp:devs*))
  (if v
    (progn
      (set_tile "dev2" v)
      (princ (strcat "\n[已填入手输框] " v))
    )
    (princ "\n[提示] 列表为空，请先点刷新。")
  )
)

;; "刷新"：重扫本机打印机
(defun dp:repop ()
  (setq *dp:devs* (dp:dev-list))
  (dp:fill "dev" *dp:devs* 0)
  (princ (strcat "\n[刷新完成] 共检测到 " (itoa (length *dp:devs*)) " 个设备"))
)

;; ============================================================
;;  5. 打印核心
;; ============================================================
;; 拼 -PLOT 应答序列；p1/p2 为 nil 时按"布局"出图，否则按"窗口"出图
;; outfile 为 nil 送打印机，否则写文件
(defun dp:seq-make (dev pap ori sc ctb p1 p2 outfile / s)
  (setq s (list "Y" "" dev pap "M" ori "N"))
  (setq s (append s (if p1 (list "W" p1 p2) (list ""))))
  (setq s (append s (list sc "0.00,0.00" "Y" ctb "Y" "N" "N" "N")))
  (append s (if outfile (list "Y" outfile "N" "Y") (list "N" "N" "Y")))
)

(defun dp:do-plot (dev pap ori sc ctb p1 p2 outfile)
  (apply 'vl-cmdf (append (list "_.-plot")
                          (dp:seq-make dev pap ori sc ctb p1 p2 outfile)))
  (princ)
)

;; 重复出 N 份：prefix 为 nil 时送打印机，否则生成 "前缀_序号.pdf"
;; 用"前缀"而不是回调函数，避免 lambda 依赖动态作用域，更好维护
(defun dp:plot-n (n dev pap ori sc ctb p1 p2 prefix / i f)
  (setq i 1)
  (while (<= i n)
    (setq f (if prefix (strcat prefix "_" (itoa i) ".pdf") nil))
    (princ (strcat "\n>>> 第 " (itoa i) " / " (itoa n) " 份"
                   (if f (strcat "  -> " f) "")))
    (dp:do-plot dev pap ori sc ctb p1 p2 f)
    (setq i (1+ i))
  )
)

(defun dp:print-layout (n dev pap ori sc ctb)
  (dp:plot-n n dev pap ori sc ctb nil nil nil)
  (princ (strcat "\n完成：当前布局共 " (itoa n) " 份。"))
)

(defun dp:pdf-layout (n dev pap sc ctb dir / nm)
  (setq nm (vla-get-Name (dp:activelayout)))
  (dp:plot-n n dev pap "L" sc ctb nil nil (strcat dir nm))
  (princ (strcat "\n完成：已输出 " (itoa n) " 份 PDF 到 " dir))
)

; ============================================================
;;  6. 图框选择
;; ============================================================
;; 逐个点选：点选先后即打印顺序
(defun dp:frames-pick (/ lst e mn mx p1 p2 ty)
  (princ "\n逐个点选图框：点选先后即出图顺序，回车结束。")
  (while (setq e (car (entsel "\n选择图框（回车结束）: ")))
    (setq ty (cdr (assoc 0 (entget e))))
    (if (member ty '("LWPOLYLINE" "POLYLINE" "INSERT"))
      (progn
        (vla-getboundingbox (vlax-ename->vla-object e) 'mn 'mx)
        (setq p1 (vlax-safearray->list mn)
              p2 (vlax-safearray->list mx))
        (setq lst (cons (list p1 p2) lst))
        (princ (strcat "   已选第 " (itoa (length lst)) " 个，外框 "
                       (rtos (abs (- (car p2) (car p1))) 2 0) " x "
                       (rtos (abs (- (cadr p2) (cadr p1))) 2 0)))
      )
      (princ "\n   该对象不是多段线或图块，已忽略。")
    )
  )
  (reverse lst)
)

;; 框选：按位置排序（自上而下、同行自左而右）
(defun dp:frames-window (/ ss cnt i e mn mx p1 p2 lst)
  (princ "\n框选图框（闭合多段线或图块，可一次多选）:")
  (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,INSERT"))))
    (progn
      (setq cnt (sslength ss) i 0 lst nil)
      (repeat cnt
        (setq e (ssname ss i))
        (vla-getboundingbox (vlax-ename->vla-object e) 'mn 'mx)
        (setq p1 (vlax-safearray->list mn)
              p2 (vlax-safearray->list mx))
        (setq lst (cons (list p1 p2) lst))
        (setq i (1+ i))
      )
      (setq lst (vl-sort lst
                  '(lambda (a b)
                     (if (equal (cadr (car a)) (cadr (car b)) 5.0)
                       (< (car (car a)) (car (car b)))
                       (> (cadr (car a)) (cadr (car b)))
                     )
                   )
                )
      )
    )
  )
  lst
)

(defun dp:choose-frames (/ k)
  (initget "P W")
  (setq k (getkword "\n选择方式 [逐个点选 P（顺序即出图顺序）/ 框选 W（按位置排序）] <P>: "))
  (if (= k "W") (dp:frames-window) (dp:frames-pick))
)

;; 多图框逐个打：每个图框按外接矩形取窗口、横竖自动定向，编号即打印顺序
(defun dp:print-frames (n dev pap sc ctb topdf dir / lst box p1 p2 w h idx tot)
  (setq lst (dp:choose-frames))
  (if lst
    (progn
      (setq idx 0)
      (setq tot (length lst))
      (foreach box lst
        (setq idx (1+ idx))
        (setq p1 (trans (car box) 0 1)
              p2 (trans (cadr box) 0 1))
        (setq w (abs (- (car p2) (car p1))))
        (setq h (abs (- (cadr p2) (cadr p1))))
        (princ (strcat "\n--- 图框 " (itoa idx) " / 共 " (itoa tot) " 个"))
        (dp:plot-n n dev pap (if (> w h) "L" "P") sc ctb p1 p2
                   (if topdf (strcat dir "图框" (dp:pad2 idx)) nil))
      )
      (princ (strcat "\n完成：共处理 " (itoa idx) " 个图框，每个 " (itoa n) " 份。"))
    )
    (princ "\n未选中对象，已取消。")
  )
)

;; 全部布局导出 PDF
(defun dp:pdf-all (dir / coll cnt i lay nm ok)
  (setq coll (vla-get-Layouts (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq cnt (vla-get-Count coll) i 0 ok 0)
  (while (< i cnt)
    (setq lay (vla-item coll i))
    (setq nm (vla-get-Name lay))
    (if (not (member nm '("Model" "模型")))
      (if (vl-catch-all-error-p
            (vl-catch-all-apply 'vla-PlotToFile (list lay (strcat dir nm ".pdf"))))
        (princ (strcat "\n  跳过（页面设置不可输出文件）: " nm))
        (setq ok (1+ ok))
      )
    )
    (setq i (1+ i))
  )
  (princ (strcat "\n完成：成功导出 " (itoa ok) " 个布局的 PDF 到 " dir))
)

;; ============================================================
;;  7. 主命令：选择界面
;; ============================================================
(defun c:PP (/ id r mode dev dev2 pap sc sc2 n ctb ori topdf dir res)
  (dp:on)
  (setq *dp:mode* "m2")
  (if (not (setq id (dp:load-dcl)))
    (dp:err "对话框加载失败，请改用 PRN / PRW / PDFALL 命令行方式。")
    (progn
      (new_dialog "dp_plot" id)
      (setq *dp:devs* (dp:dev-list))
      (dp:fill "dev" *dp:devs* 0)
      (princ (strcat "\n已自动读取本机打印机 " (itoa (length *dp:devs*))
                     " 个（系统打印机 + .pc3 + PDF 驱动，默认打印机排第一）"))
      (dp:fill "ctb" (dp:ctb-list) 0)
      (dp:fill "sc" (dp:sc-list) 0)
      (dp:fill "ori" (list "横向(L)" "纵向(P)") 0)
      (dp:fill "outp" (list "打印机" "PDF文件") 0)
      (set_tile "pap" "A3")
      (set_tile "sc2" "1:100")
      (set_tile "num" "1")
      (set_tile "dir" (getvar "DWGPREFIX"))
      (set_tile "dev2" "")
      (set_tile "m1" "0")
      (set_tile "m2" "1")
      (set_tile "m3" "0")
      (action_tile "m1" "(dp:pick \"m1\")")
      (action_tile "m2" "(dp:pick \"m2\")")
      (action_tile "m3" "(dp:pick \"m3\")")
      (action_tile "refr" "(dp:repop)")
      (action_tile "copy" "(dp:movedev)")
      (action_tile "accept" "(dp:accept)")
      (setq r (start_dialog))
      (unload_dialog id)
      (dp:del-dcl)
      (if (= r 1)
        (progn
          (setq res *dp:res*
                mode (nth 0 res)
                dev  (nth 1 res)
                dev2 (nth 2 res)
                pap  (nth 3 res)
                sc2  (nth 5 res)
                n    (atoi (nth 6 res))
                dir  (nth 10 res))
          ;; 手输框有值即覆盖下拉选择
          (if (> (strlen dev2) 0) (setq dev dev2))
          (if (dp:blank pap) (setq pap "A3"))
          (setq sc (nth (atoi (nth 4 res)) *dp:scv*))
          (if (= sc "?") (setq sc (if (dp:blank sc2) "F" sc2)))
          (if (< n 1) (setq n 1))
          (setq ctb (nth (atoi (nth 7 res)) *dp:ctbv*))
          (setq ori (if (= (atoi (nth 8 res)) 1) "P" "L"))
          (setq topdf (or (= mode "m3") (= (atoi (nth 9 res)) 1)))
          (setq dir (dp:fixdir dir))
          ;; 出 PDF 时设备必须是能写文件的驱动
          (if (and topdf (not (vl-string-search "PDF" dev)))
            (setq dev "DWG To PDF.pc3"))
          ;; 打印机为空则退回默认打印机；仍为空则中止
          (if (and (not (= mode "m3")) (dp:blank dev))
            (setq dev (dp:def-printer)))
          (if (and (not (= mode "m3")) (dp:blank dev))
            (dp:err "未选定打印机。请在对话框选择，或用 PRW 命令行方式。")
            (cond
              ((= mode "m3") (dp:pdf-all dir))
              ((= mode "m1") (if topdf
                               (dp:pdf-layout n dev pap sc ctb dir)
                               (dp:print-layout n dev pap ori sc ctb)))
              ((= mode "m2") (dp:print-frames n dev pap sc ctb topdf dir))
            )
          )
        )
      )
    )
  )
  (dp:off)
  (princ)
)

;; ============================================================
;;  8. 命令行版
;; ============================================================
;; 取串型提示，空则用默认值
(defun dp:ask (msg def)
  (getstring t (strcat "\n" msg " <" def ">: "))
)

(defun dp:askv (msg def / s)
  (setq s (dp:ask msg def))
  (if (dp:blank s) def s)
)

(defun dp:askn (msg def / s)
  (setq s (getint (strcat "\n" msg " <" (itoa def) ">: ")))
  (if (null s) def s)
)

(defun c:PRN (/ n dev pap ori sc ctb)
  (dp:on)
  (setq n (dp:askn "打印份数" 1))
  (setq dev (dp:askv "打印机/绘图仪名称" (or (dp:def-printer) "")))
  (setq pap (dp:askv "图纸尺寸（如 A3）" "A3"))
  (setq ori (dp:askv "方向 [横向 L / 纵向 P]" "L"))
  (setq sc (dp:askv "比例（F 或 1:100 等）" "F"))
  (setq ctb (dp:askv "打印样式表（彩色 acad.ctb / 黑白 monochrome.ctb）" "acad.ctb"))
  (if (dp:blank dev)
    (dp:err "未指定打印机。")
    (dp:print-layout n dev pap ori sc ctb)
  )
  (dp:off)
  (princ)
)

(defun c:PRW (/ n dev pap sc ctb)
  (dp:on)
  (setq n (dp:askn "每张份数" 1))
  (setq dev (dp:askv "打印机/绘图仪名称" (or (dp:def-printer) "")))
  (setq pap (dp:askv "图纸尺寸（如 A3）" "A3"))
  (setq sc (dp:askv "比例（F 或 1:100 等）" "F"))
  (setq ctb (dp:askv "打印样式表" "acad.ctb"))
  (if (dp:blank dev)
    (dp:err "未指定打印机。")
    (dp:print-frames n dev pap sc ctb nil (dp:fixdir nil))
  )
  (dp:off)
  (princ)
)

(defun c:PDFN (/ n dir lay nm i f ok)
  (dp:on)
  (setq n (dp:askn "输出份数" 1))
  (setq dir (dp:fixdir (dp:askv "输出目录（回车=图形目录）" (getvar "DWGPREFIX"))))
  (setq lay (dp:activelayout))
  (setq nm (vla-get-Name lay))
  (setq i 1 ok 0)
  (while (<= i n)
    (setq f (strcat dir nm "_" (itoa i) ".pdf"))
    (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-PlotToFile (list lay f)))
      (princ (strcat "\n失败：布局《" nm "》页面设置里须是 DWG To PDF.pc3"))
      (setq ok (1+ ok))
    )
    (setq i (1+ i))
  )
  (princ (strcat "\n完成：成功输出 " (itoa ok) " 份 PDF 到 " dir))
  (dp:off)
  (princ)
)

(defun c:PDFALL (/ dir)
  (dp:on)
  (setq dir (dp:fixdir (dp:askv "输出目录（回车=图形目录）" (getvar "DWGPREFIX"))))
  (dp:pdf-all dir)
  (dp:off)
  (princ)
)

(princ "\n;; 已加载： PP 界面打印 | PRN 打N份 | PRW 多图框 | PDFN N份PDF | PDFALL 全部布局")
(princ)
</content>
