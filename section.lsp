;;; ============================================================================
;;; section.lsp - 地形切剖面插件 (SEC / MSEC / CSEC)
;;; 提取并改进自 acaddoc.lsp 中的 PM / CPM 命令
;;; 功能特性:
;;;   1. 命令 SEC : 单条剖面线切剖面（拾取剖面线、名称、原点）
;;;   2. 命令 MSEC: 批量剖切（框选多条剖面线及可选文字自动配对，自上而下按净间距排列）
;;;   3. 命令 CSEC: 清除已缓存的地形线图层列表，便于重新选取图层
;;;   4. 起终点线性外推: 当剖面线首尾未直接与等高线相交时，按端内侧相邻两点坡度
;;;      线性外推至起终点，消除水平拉平（平延）现象
;;;   5. 完善兜底机制: 使用局部 *error* + vl-catch-all-apply + UNDO 事务回滚，
;;;      覆盖文字样式缺失、用户取消、无交点/单交点、里程重合除零、图层锁定等异常
;;; ============================================================================

(vl-load-com)

;;; 全局图层缓存（可通过 CSEC 命令重置）
(if (not (boundp '*sec-layer-list*))
  (setq *sec-layer-list* nil)
)

;;; ----------------------------------------------------------------------------
;;; 通用安全调用与基础辅助函数
;;; ----------------------------------------------------------------------------

;;; 函数: sec:try
;;; 用途: 类似 try-catch 封装，返回 (T . 结果) 或 (nil . 错误信息)
(defun sec:try (fn args / res)
  (setq res (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p res)
    (cons nil (vl-catch-all-error-message res))
    (cons T res)
  )
)

;;; 函数: sec:try-val
;;; 用途: 安全调用并在成功时返回结果，失败时返回 nil
(defun sec:try-val (fn args / res)
  (setq res (sec:try fn args))
  (if (car res) (cdr res) nil)
)

;;; 函数: sec:in-list-p
;;; 用途: 判断元素是否包含在列表中
(defun sec:in-list-p (elem lst)
  (if (member elem lst) T nil)
)

;;; 函数: sec:is-between-p
;;; 用途: 判断点 pp 是否位于二维线段 p1-p2 之间（容差 1e-7）
(defun sec:is-between-p (pp p1 p2 / d1 d2 dd)
  (setq d1 (distance p1 pp)
        d2 (distance p2 pp)
        dd (distance p1 p2)
  )
  (and
    (< (+ d1 d2) (+ dd 1e-7))
    (< (- dd 1e-7) (+ d1 d2))
  )
)

;;; 函数: sec:dist-from-start
;;; 用途: 计算点 pp 沿剖面折线 corslst 到起点的累计路径距离
(defun sec:dist-from-start (pp corslst / pt2d n i distfs p1 p2 found)
  (setq pt2d   (list (car pp) (cadr pp))
        n      (length corslst)
        i      1
        distfs 0.0
        found  nil
  )
  (while (and (< i n) (not found))
    (setq p1 (nth (1- i) corslst)
          p2 (nth i corslst)
    )
    (if (sec:is-between-p pt2d p1 p2)
      (setq distfs (+ distfs (distance p1 pt2d))
            found  T
      )
      (setq distfs (+ distfs (distance p1 p2))
            i      (1+ i)
      )
    )
  )
  (if found distfs nil)
)

;;; 函数: sec:pt-to-seg-dist
;;; 用途: 计算二维点 pt 到线段 p1-p2 的最短距离
(defun sec:pt-to-seg-dist (pt p1 p2 / px py ax ay bx by dx dy len2 tval qx qy)
  (setq px   (car pt)
        py   (cadr pt)
        ax   (car p1)
        ay   (cadr p1)
        bx   (car p2)
        by   (cadr p2)
        dx   (- bx ax)
        dy   (- by ay)
        len2 (+ (* dx dx) (* dy dy))
  )
  (if (<= len2 1e-12)
    (distance (list px py) (list ax ay))
    (progn
      (setq tval (/ (+ (* (- px ax) dx) (* (- py ay) dy)) len2))
      (if (< tval 0.0) (setq tval 0.0))
      (if (> tval 1.0) (setq tval 1.0))
      (setq qx (+ ax (* tval dx))
            qy (+ ay (* tval dy))
      )
      (distance (list px py) (list qx qy))
    )
  )
)

;;; 函数: sec:pt-to-poly-dist
;;; 用途: 计算二维点 pt 到折线顶点表 corslst 的最短距离
(defun sec:pt-to-poly-dist (pt corslst / n i mind d)
  (setq n (length corslst))
  (cond
    ((= n 0) 1e99)
    ((= n 1) (distance (list (car pt) (cadr pt)) (car corslst)))
    (T
     (setq i    1
           mind 1e99
     )
     (while (< i n)
       (setq d (sec:pt-to-seg-dist pt (nth (1- i) corslst) (nth i corslst)))
       (if (< d mind) (setq mind d))
       (setq i (1+ i))
     )
     mind
    )
  )
)

;;; 函数: sec:resolve-textstyle
;;; 用途: 优先使用目标文字样式，不存在时安全回退到当前默认样式
(defun sec:resolve-textstyle (preferred / cur-style)
  (cond
    ((tblsearch "STYLE" preferred) preferred)
    ((and (setq cur-style (getvar "TEXTSTYLE")) (tblsearch "STYLE" cur-style)) cur-style)
    (T "Standard")
  )
)

;;; 函数: sec:layer-locked-p
;;; 用途: 判断指定图层是否处于锁定状态
(defun sec:layer-locked-p (layer-name / lyr-data)
  (setq lyr-data (tblsearch "LAYER" layer-name))
  (if lyr-data
    (= 4 (logand 4 (cdr (assoc 70 lyr-data))))
    nil
  )
)

;;; 函数: sec:clean-mtext
;;; 用途: 将多行文字中的常见格式控制符尽量清理为纯文本
(defun sec:clean-mtext (raw / semi-pos result ch next-ch len i)
  (if (not (eq (type raw) 'STR))
    ""
    (progn
      (setq result ""
            len    (strlen raw)
            i      1
      )
      (while (<= i len)
        (setq ch (substr raw i 1))
        (cond
          ((= ch "\\")
           (if (< i len)
             (progn
               (setq next-ch (substr raw (1+ i) 1))
               (cond
                 ((member next-ch '("P" "p" "~"))
                  (setq result (strcat result " ")
                        i (+ i 2))
                 )
                 ((member next-ch '("f" "F" "H" "W" "C" "Q" "T" "A"))
                  (setq semi-pos (vl-string-search ";" raw i))
                  (if semi-pos
                    (setq i (+ semi-pos 2))
                    (setq i (+ i 2))
                  )
                 )
                 ((member next-ch '("{" "}" "\\"))
                  (setq result (strcat result next-ch)
                        i (+ i 2))
                 )
                 (T (setq i (+ i 2)))
               )
             )
             (setq i (1+ i))
           )
          )
          ((or (= ch "{") (= ch "}"))
           (setq i (1+ i))
          )
          (T
           (setq result (strcat result ch)
                 i (1+ i))
          )
        )
      )
      (vl-string-trim " \t\r\n" result)
    )
  )
)

;;; 函数: sec:safe-add-text
;;; 用途: 安全创建单行文字对象并设置对齐方式、比例因子、颜色和样式
(defun sec:safe-add-text (mspace str pt ht align color style-name / res tobj)
  (setq res (sec:try 'vla-addtext (list mspace str (vlax-3d-point pt) ht)))
  (if (car res)
    (progn
      (setq tobj (cdr res))
      (sec:try 'vla-put-Alignment (list tobj align))
      (sec:try 'vla-put-TextAlignmentPoint (list tobj (vlax-3d-point pt)))
      (sec:try 'vla-put-ScaleFactor (list tobj 0.7))
      (if color (sec:try 'vla-put-Color (list tobj color)))
      (if style-name (sec:try 'vla-put-StyleName (list tobj style-name)))
      tobj
    )
    nil
  )
)

;;; 函数: sec:safe-add-line
;;; 用途: 安全创建直线并设置颜色
(defun sec:safe-add-line (mspace p1 p2 color / res lobj)
  (setq res (sec:try 'vla-addline (list mspace (vlax-3d-point p1) (vlax-3d-point p2))))
  (if (car res)
    (progn
      (setq lobj (cdr res))
      (if color (sec:try 'vla-put-color (list lobj color)))
      lobj
    )
    nil
  )
)

;;; 函数: sec:make-lwpoly
;;; 用途: 根据二维坐标扁平列表创建轻量多段线
(defun sec:make-lwpoly (mspace flat-coords / n sa res)
  (setq n  (length flat-coords)
        sa (vlax-make-safearray vlax-vbDouble (cons 0 (1- n)))
  )
  (vlax-safearray-fill sa flat-coords)
  (setq res (sec:try 'vla-AddLightWeightPolyline (list mspace sa)))
  (if (car res) (cdr res) nil)
)

;;; 函数: sec:dedup-points
;;; 用途: 对已按 x 排序的点对列表去重（合并里程差 <= 1e-6 的点，防止除零）
(defun sec:dedup-points (pts / res prev pt)
  (setq res  nil
        prev nil
  )
  (foreach pt pts
    (if (or (null prev) (> (abs (- (car pt) (car prev))) 1e-6))
      (setq res  (append res (list pt))
            prev pt
      )
    )
  )
  res
)

;;; 函数: sec:infer-contour-interval
;;; 用途: 从高程列表中提取去重后相邻最小正高差作为等高距 ΔH（容差 1e-4）
;;; 返回: 正浮点数或 nil（无法推断时）
(defun sec:infer-contour-interval (elevs / sorted uniq prev e i n diff min-diff)
  (setq sorted nil)
  (foreach e elevs
    (if (numberp e)
      (setq sorted (cons e sorted))
    )
  )
  (if (< (length sorted) 2)
    nil
    (progn
      (setq sorted (vl-sort sorted '<)
            uniq   nil
            prev   nil
      )
      (foreach e sorted
        (if (or (null prev) (> (- e prev) 1e-4))
          (setq uniq (append uniq (list e))
                prev e
          )
        )
      )
      (setq n        (length uniq)
            i        1
            min-diff nil
      )
      (while (< i n)
        (setq diff (- (nth i uniq) (nth (1- i) uniq)))
        (if (and (> diff 1e-4) (or (null min-diff) (< diff min-diff)))
          (setq min-diff diff)
        )
        (setq i (1+ i))
      )
      min-diff
    )
  )
)

;;; 函数: sec:clamp-extrap-dy
;;; 用途: 平滑渐近饱和约束: Δy * ΔH / (|Δy| + ΔH)，保证外推高差严格小于 ΔH
(defun sec:clamp-extrap-dy (dy-lin delta-h)
  (if (or (null delta-h) (<= delta-h 1e-4))
    0.0
    (/ (* dy-lin delta-h) (+ (abs dy-lin) delta-h))
  )
)

;;; 函数: sec:extrapolate-ends
;;; 用途: 按相邻两点坡度线性外推起终点高程，并结合等高距做平滑渐近约束
;;; 参数: delta-h 可选等高距；若为 nil 则自动从 pts 推断
;;; 返回: (list 补齐后点表 状态标记)
;;;       状态标记: 'ok | 'single-point
(defun sec:extrapolate-ends (pts total-len delta-h / n p1 p2 pn-1 pn
                                                   dx-start dx-end k-start k-end
                                                   dy-lin y-start y-end out-pts status)
  (setq n       (length pts)
        out-pts pts
        status  'ok
  )
  (if (null delta-h)
    (setq delta-h (sec:infer-contour-interval (mapcar 'cadr pts)))
  )
  (cond
    ((= n 0)
     (setq out-pts nil)
    )
    ((= n 1)
     ;; 仅 1 个交点时无法计算坡度，退化为单点平延并给出状态提示
     (setq status 'single-point)
     (if (< 1e-7 (car (car out-pts)))
       (setq out-pts (cons (list 0.0 (cadr (car out-pts))) out-pts))
     )
     (if (> (- total-len 1e-7) (car (last out-pts)))
       (setq out-pts (append out-pts (list (list total-len (cadr (last out-pts))))))
     )
    )
    (T
     ;; 使用原始排序去重后的首尾各两点计算斜率，避免受前序插入影响
     (setq p1   (nth 0 pts)
           p2   (nth 1 pts)
           pn-1 (nth (- n 2) pts)
           pn   (nth (1- n) pts)
     )
     ;; 起点 x = 0.0 线性外推 + 平滑饱和约束（严格不超过等高距 ΔH）
     (if (< 1e-7 (car p1))
       (progn
         (setq dx-start (- (car p2) (car p1)))
         (if (> (abs dx-start) 1e-9)
           (setq k-start (/ (- (cadr p2) (cadr p1)) dx-start)
                 dy-lin  (* k-start (- 0.0 (car p1)))
                 y-start (+ (cadr p1) (sec:clamp-extrap-dy dy-lin delta-h))
           )
           (setq y-start (cadr p1))
         )
         (setq out-pts (cons (list 0.0 y-start) out-pts))
       )
     )
     ;; 终点 x = total-len 线性外推 + 平滑饱和约束（严格不超过等高距 ΔH）
     (if (> (- total-len 1e-7) (car pn))
       (progn
         (setq dx-end (- (car pn) (car pn-1)))
         (if (> (abs dx-end) 1e-9)
           (setq k-end  (/ (- (cadr pn) (cadr pn-1)) dx-end)
                 dy-lin (* k-end (- total-len (car pn)))
                 y-end  (+ (cadr pn) (sec:clamp-extrap-dy dy-lin delta-h))
           )
           (setq y-end (cadr pn))
         )
         (setq out-pts (append out-pts (list (list total-len y-end))))
       )
     )
    )
  )
  (list out-pts status)
)

;;; 函数: sec:round-min-10 / sec:round-max-10
;;; 用途: 计算标尺上下边界（10 的整数倍，并上下各留出裕量，兼容正负高程）
(defun sec:round-min-10 (val / q)
  (setq q (fix (/ val 10.0)))
  (if (and (< val 0.0) (/= val (* 10.0 q)))
    (setq q (1- q))
  )
  (- (* 10.0 q) 10.0)
)

(defun sec:round-max-10 (val / q)
  (setq q (fix (/ val 10.0)))
  (if (and (> val 0.0) (/= val (* 10.0 q)))
    (setq q (1+ q))
  )
  (+ (* 10.0 q) 10.0)
)

;;; ----------------------------------------------------------------------------
;;; 自然排序与批量命名辅助函数
;;; ----------------------------------------------------------------------------

;;; 函数: sec:digit-char-p
(defun sec:digit-char-p (ch / code)
  (setq code (ascii ch))
  (and (>= code 48) (<= code 57))
)

;;; 函数: sec:tokenize-natural
;;; 用途: 将字符串拆分为 (数字片段/大写文本片段) 列表供自然排序
(defun sec:tokenize-natural (str / len i ch is-num buf tokens)
  (setq str    (if str str "")
        len    (strlen str)
        i      1
        tokens nil
  )
  (while (<= i len)
    (setq ch     (substr str i 1)
          is-num (sec:digit-char-p ch)
          buf    ""
    )
    (while (and (<= i len) (eq (sec:digit-char-p (substr str i 1)) is-num))
      (setq buf (strcat buf (substr str i 1))
            i   (1+ i)
      )
    )
    (if is-num
      (setq tokens (append tokens (list (list 'num (atof buf) buf))))
      (setq tokens (append tokens (list (list 'str (strcase buf)))))
    )
  )
  tokens
)

;;; 函数: sec:natural-cmp
;;; 用途: 自然排序三向比较，返回 -1 / 0 / 1
(defun sec:natural-cmp (s1 s2 / t1 t2 a b ta tb cmp)
  (setq t1  (sec:tokenize-natural s1)
        t2  (sec:tokenize-natural s2)
        cmp 0
  )
  (while (and (= cmp 0) t1 t2)
    (setq a  (car t1)
          b  (car t2)
          ta (car a)
          tb (car b)
    )
    (cond
      ((and (= ta 'num) (= tb 'num))
       (cond
         ((< (cadr a) (cadr b)) (setq cmp -1))
         ((> (cadr a) (cadr b)) (setq cmp 1))
         ((< (caddr a) (caddr b)) (setq cmp -1))
         ((> (caddr a) (caddr b)) (setq cmp 1))
       )
      )
      ((and (= ta 'num) (= tb 'str))
       (setq cmp -1)
      )
      ((and (= ta 'str) (= tb 'num))
       (setq cmp 1)
      )
      (T
       (cond
         ((< (cadr a) (cadr b)) (setq cmp -1))
         ((> (cadr a) (cadr b)) (setq cmp 1))
       )
      )
    )
    (setq t1 (cdr t1)
          t2 (cdr t2)
    )
  )
  (if (= cmp 0)
    (cond
      ((and (null t1) t2) (setq cmp -1))
      ((and t1 (null t2)) (setq cmp 1))
    )
  )
  cmp
)

;;; 函数: sec:batch-item-less-p
;;; 用途: 批量剖面项严格弱序比较器
;;; 规则: 有名称者优先按自然排序；同名或无名称者按地图从北到南、从西到东，最后按选序
(defun sec:batch-item-less-p (a b / ha hb na nb cmp ya yb xa xb ia ib)
  (setq ha (cdr (assoc 'has-name a))
        hb (cdr (assoc 'has-name b))
        na (cdr (assoc 'raw-name a))
        nb (cdr (assoc 'raw-name b))
        ya (cdr (assoc 'mid-y a))
        yb (cdr (assoc 'mid-y b))
        xa (cdr (assoc 'mid-x a))
        xb (cdr (assoc 'mid-x b))
        ia (cdr (assoc 'orig-idx a))
        ib (cdr (assoc 'orig-idx b))
  )
  (cond
    ((and ha (not hb)) T)
    ((and (not ha) hb) nil)
    ((and ha hb (/= 0 (setq cmp (sec:natural-cmp na nb))))
     (< cmp 0)
    )
    ((> ya (+ yb 1e-3)) T)
    ((< ya (- yb 1e-3)) nil)
    ((< xa (- xb 1e-3)) T)
    ((> xa (+ xb 1e-3)) nil)
    (T (< ia ib))
  )
)

;;; ----------------------------------------------------------------------------
;;; 核心共享流水线: 剖面线解析、求交外推、剖面图绘制
;;; ----------------------------------------------------------------------------

;;; 函数: sec:prepare-work-line
;;; 用途: 解析剖面线几何，按 pick-pt（若为 nil 则保持图元自身起点方向）生成 corslst
;;; 返回: (list T data-alist) 或 (list nil err-msg)
(defun sec:prepare-work-line (mspace ename lineobj obj-name pick-pt /
                              line-lyr coords-var lcors p1 p2 work-obj
                              temlineobj orig-elev i di corslst len-val)
  (setq line-lyr   (sec:try-val 'vla-get-layer (list lineobj))
        temlineobj nil
        orig-elev  nil
        work-obj   nil
        lcors      nil
  )
  (cond
    ((and (= obj-name "AcDbPolyline") (not (and line-lyr (sec:layer-locked-p line-lyr))))
     (setq coords-var (sec:try-val 'vla-get-coordinates (list lineobj)))
     (if coords-var
       (setq lcors     (vlax-safearray->list (vlax-variant-value coords-var))
             orig-elev (sec:try-val 'vla-get-elevation (list lineobj))
             work-obj  lineobj
       )
     )
    )
    ((= obj-name "AcDbPolyline")
     ;; 所在图层被锁定时，创建临时副本用于求交，避免修改锁定对象报错
     (setq coords-var (sec:try-val 'vla-get-coordinates (list lineobj)))
     (if coords-var
       (progn
         (setq lcors    (vlax-safearray->list (vlax-variant-value coords-var))
               work-obj (sec:make-lwpoly mspace lcors)
         )
         (if work-obj
           (setq temlineobj T)
         )
       )
     )
    )
    ((= obj-name "AcDbLine")
     ;; AcDbLine 转为临时轻量多段线以统一设置高程和获取长度
     (setq p1 (sec:try-val 'vla-get-StartPoint (list lineobj))
           p2 (sec:try-val 'vla-get-EndPoint (list lineobj))
     )
     (if (and p1 p2)
       (progn
         (setq p1       (vlax-safearray->list (vlax-variant-value p1))
               p2       (vlax-safearray->list (vlax-variant-value p2))
               lcors    (list (car p1) (cadr p1) (car p2) (cadr p2))
               work-obj (sec:make-lwpoly mspace lcors)
         )
         (if work-obj
           (setq temlineobj T)
         )
       )
     )
    )
  )

  (cond
    ((null work-obj)
     (list nil "无法读取剖面线坐标或创建临时求交对象（请检查当前图层是否可写）。")
    )
    ((< (length lcors) 4)
     (if temlineobj (sec:try 'vla-delete (list work-obj)))
     (list nil "剖面线顶点数不足 2 个。")
    )
    (T
     (setq len-val (sec:try-val 'vla-get-length (list work-obj)))
     (if (not (numberp len-val))
       (progn
         (if temlineobj (sec:try 'vla-delete (list work-obj)))
         (list nil "无法获取剖面线长度。")
       )
       (progn
         ;; 若提供 pick-pt（SEC 单选），则离点击位置较近端为起点；否则（MSEC 批量）尊重图元自身起点
         (setq p1 (list (nth 0 lcors) (nth 1 lcors) 0.0)
               p2 (list (nth (- (length lcors) 2) lcors) (last lcors) 0.0)
         )
         (if (and pick-pt (> (distance pick-pt p1) (distance pick-pt p2)))
           (setq i (- (length lcors) 2) di -2)
           (setq i 0 di 2)
         )
         (setq corslst nil)
         (repeat (/ (length lcors) 2)
           (setq corslst (append corslst (list (list (nth i lcors) (nth (1+ i) lcors))))
                 i       (+ i di)
           )
         )
         (list T (list (cons 'orig-ename ename)
                       (cons 'work-obj work-obj)
                       (cons 'temp-flag temlineobj)
                       (cons 'orig-elev orig-elev)
                       (cons 'corslst corslst)
                       (cons 'length len-val)))
       )
     )
    )
  )
)

;;; 函数: sec:release-work-line
;;; 用途: 清理临时多段线或恢复原剖面线高程
(defun sec:release-work-line (line-data / work-obj temp-flag orig-elev)
  (setq work-obj  (cdr (assoc 'work-obj line-data))
        temp-flag (cdr (assoc 'temp-flag line-data))
        orig-elev (cdr (assoc 'orig-elev line-data))
  )
  (cond
    ((and temp-flag work-obj (not (sec:try-val 'vlax-erased-p (list work-obj))))
     (sec:try 'vla-delete (list work-obj))
    )
    ((and (not temp-flag) work-obj (not (sec:try-val 'vlax-erased-p (list work-obj))) (numberp orig-elev))
     (sec:try 'vla-put-elevation (list work-obj orig-elev))
    )
  )
)

;;; 函数: sec:collect-section-points
;;; 用途: 收集一条剖面线的原始交点里程/高程并排序去重
;;; 返回: (list T pmlist total-len) 或 (list nil err-msg)
(defun sec:collect-section-points (line-data hxscale do-zoom /
                                   orig-ename work-obj temp-flag corslst total-len
                                   ss temp-ename ss-len i plobj plele elev-res
                                   inter-res sa-val interpoints j pt-3d distp0
                                   pmlist err-msg)
  (setq orig-ename (cdr (assoc 'orig-ename line-data))
        work-obj   (cdr (assoc 'work-obj line-data))
        temp-flag  (cdr (assoc 'temp-flag line-data))
        corslst    (cdr (assoc 'corslst line-data))
        total-len  (* (cdr (assoc 'length line-data)) hxscale)
        err-msg    nil
  )

  (if do-zoom
    (progn
      (command "._zoom" "_e")
      (setq *sec-zoomed* T)
    )
  )

  (setq ss (ssget "_F" corslst '((0 . "LWPOLYLINE,POLYLINE"))))
  (if ss
    (progn
      (if (and orig-ename (ssmemb orig-ename ss))
        (ssdel orig-ename ss)
      )
      (if temp-flag
        (progn
          (setq temp-ename (sec:try-val 'vlax-vla-object->ename (list work-obj)))
          (if (and temp-ename (ssmemb temp-ename ss))
            (ssdel temp-ename ss)
          )
        )
      )
    )
  )

  (if do-zoom
    (progn
      (command "._zoom" "_p")
      (setq *sec-zoomed* nil)
    )
  )

  (if (or (null ss) (= 0 (sslength ss)))
    (list nil "未找到与剖面线相交的地形线。")
    (progn
      (setq pmlist nil
            i      0
            ss-len (sslength ss)
      )
      (while (and (null err-msg) (< i ss-len))
        (setq plobj (sec:try-val 'vlax-ename->vla-object (list (ssname ss i))))
        (if (and plobj
                 (vlax-property-available-p plobj "elevation")
                 (sec:in-list-p (sec:try-val 'vla-get-layer (list plobj)) *sec-layer-list*)
            )
          (progn
            (setq plele (sec:try-val 'vla-get-elevation (list plobj)))
            (if (numberp plele)
              (progn
                (setq elev-res (sec:try 'vla-put-elevation (list work-obj plele)))
                (if (not (car elev-res))
                  (setq err-msg (strcat "无法调整求交高程（当前图层可能已锁定）: " (cdr elev-res)))
                  (progn
                    (setq inter-res (sec:try 'vla-IntersectWith (list work-obj plobj acExtendNone)))
                    (if (car inter-res)
                      (progn
                        (setq sa-val (vlax-variant-value (cdr inter-res)))
                        (if (and (= (type sa-val) 'safearray)
                                 (>= (vlax-safearray-get-u-bound sa-val 1) 2))
                          (progn
                            (setq interpoints (vlax-safearray->list sa-val)
                                  j           0
                            )
                            (while (<= (+ j 2) (1- (length interpoints)))
                              (setq pt-3d  (list (nth j interpoints)
                                                 (nth (1+ j) interpoints)
                                                 (nth (+ j 2) interpoints))
                                    distp0 (sec:dist-from-start pt-3d corslst)
                              )
                              (if distp0
                                (setq pmlist (append pmlist (list (list (* distp0 hxscale) plele))))
                              )
                              (setq j (+ j 3))
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )

      (cond
        (err-msg (list nil err-msg))
        ((null pmlist) (list nil "所选图层内未检测到有效交点。"))
        (T
         (setq pmlist (vl-sort pmlist (function (lambda (e1 e2) (< (car e1) (car e2)))))
               pmlist (sec:dedup-points pmlist)
         )
         (if (null pmlist)
           (list nil "有效交点数据为空。")
           (list T pmlist total-len)
         )
        )
      )
    )
  )
)

;;; 函数: sec:finalize-section-profile
;;; 用途: 对排序去重后的交点进行带等高距约束的起终点外推，并计算标尺极值
;;; 返回: (list T pmlist min-bar max-bar total-len status) 或 (list nil err-msg)
(defun sec:finalize-section-profile (pmlist total-len fallback-dh /
                                     sec-dh eff-dh extrap-res extrap-status
                                     pt minelev maxelev min-bar max-bar)
  (setq sec-dh (sec:infer-contour-interval (mapcar 'cadr pmlist))
        eff-dh (cond
                 ((and sec-dh fallback-dh) (min sec-dh fallback-dh))
                 (sec-dh sec-dh)
                 (fallback-dh fallback-dh)
                 (T nil)
               )
        extrap-res    (sec:extrapolate-ends pmlist total-len eff-dh)
        pmlist        (nth 0 extrap-res)
        extrap-status (nth 1 extrap-res)
  )
  (if (null pmlist)
    (list nil "有效交点数据为空。")
    (progn
      (setq minelev (cadr (car pmlist))
            maxelev (cadr (car pmlist))
      )
      (foreach pt pmlist
        (setq minelev (min minelev (cadr pt))
              maxelev (max maxelev (cadr pt))
        )
      )
      (setq min-bar (sec:round-min-10 minelev)
            max-bar (sec:round-max-10 maxelev)
      )
      (list T pmlist min-bar max-bar total-len extrap-status)
    )
  )
)

;;; 函数: sec:compute-section-profile
;;; 用途: 计算单条剖面线的交点里程/高程、线性外推并输出标尺极值
;;; 返回: (list T pmlist min-bar max-bar total-len status) 或 (list nil err-msg)
(defun sec:compute-section-profile (line-data hxscale do-zoom / col-res)
  (setq col-res (sec:collect-section-points line-data hxscale do-zoom))
  (if (not (car col-res))
    col-res
    (sec:finalize-section-profile (nth 1 col-res) (nth 2 col-res) nil)
  )
)

;;; 函数: sec:draw-section-profile
;;; 用途: 在原点 (xzero, yzero) 处绘制剖面地形线、标尺与标题
;;; 返回: 成功返回 T，失败返回 nil
(defun sec:draw-section-profile (mspace pmlist min-bar max-bar total-len xzero yzero namestr /
                                 pml pt xi yi prof-poly p1 p2 p3 p4 p5 p6 x0 y0 fz-poly style-name cur-bar)
  (setq pml nil)
  (foreach pt pmlist
    (setq xi  (+ (car pt) xzero)
          yi  (- (+ (cadr pt) yzero) min-bar)
          pml (append pml (list xi yi))
    )
  )
  (setq prof-poly (sec:make-lwpoly mspace pml))
  (if (null prof-poly)
    nil
    (progn
      (sec:try 'vla-put-color (list prof-poly acwhite))

      ;; 标尺边框与基准线
      (setq p1 (list xzero yzero)
            p2 (list xzero (+ (- max-bar min-bar) yzero))
            p3 (list (- xzero 1.5) yzero)
            p4 (list (car p3) (cadr p2))
            p5 (list (+ xzero total-len) yzero)
      )
      (sec:safe-add-line mspace p1 p2 acgreen)
      (sec:safe-add-line mspace p3 p4 acgreen)
      (sec:safe-add-line mspace p1 p3 acgreen)
      (sec:safe-add-line mspace p2 p4 acgreen)
      (sec:safe-add-line mspace p1 p5 acgreen)

      ;; 标尺内每隔 20 单位绘制 10 单位宽绿色填充条
      (setq x0 (- xzero 0.75)
            y0 (cadr p2)
      )
      (while (> y0 yzero)
        (setq fz-poly (sec:make-lwpoly mspace (list x0 y0 x0 (- y0 10.0))))
        (if fz-poly
          (progn
            (sec:try 'vla-put-color (list fz-poly acgreen))
            (sec:try 'vla-put-ConstantWidth (list fz-poly 1.5))
          )
        )
        (setq y0 (- y0 20.0))
      )

      ;; 解析文字样式（不存在 Romand10 时回退到当前默认样式）
      (setq style-name (sec:resolve-textstyle "Romand10"))

      ;; 标尺刻度文字
      (setq x0      (- xzero 2.5)
            y0      (cadr p2)
            cur-bar max-bar
      )
      (while (> cur-bar min-bar)
        (sec:safe-add-text mspace
                           (itoa (fix (if (>= cur-bar 0.0) (+ cur-bar 0.5) (- cur-bar 0.5))))
                           (list x0 y0)
                           2.5
                           acAlignmentMiddleRight
                           acgreen
                           style-name
        )
        (setq y0      (- y0 10.0)
              cur-bar (- cur-bar 10.0)
        )
      )

      ;; 剖面标题文字（Section-xxx）
      (setq p6 (list (+ xzero (/ total-len 2.0)) yzero))
      (sec:safe-add-text mspace
                         namestr
                         p6
                         5.0
                         acAlignmentBottomCenter
                         nil
                         style-name
      )
      T
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; 交互拾取辅助函数
;;; ----------------------------------------------------------------------------

;;; 函数: sec:pick-terrain-layers
;;; 用途: 引导用户选取地形线以获取图层列表
(defun sec:pick-terrain-layers (/ ssdxx i cnt ent obj lyr new-list)
  (prompt "\n请选择地形线以识别图层（支持多段线，回车/ESC取消）：")
  (setq ssdxx (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
  (if (null ssdxx)
    nil
    (progn
      (setq i 0
            cnt (sslength ssdxx)
            new-list nil
      )
      (while (< i cnt)
        (setq ent (ssname ssdxx i)
              obj (sec:try-val 'vlax-ename->vla-object (list ent))
        )
        (if obj
          (progn
            (setq lyr (sec:try-val 'vla-get-layer (list obj)))
            (if (and lyr (not (sec:in-list-p lyr new-list)))
              (setq new-list (append new-list (list lyr)))
            )
          )
        )
        (setq i (1+ i))
      )
      new-list
    )
  )
)

;;; 函数: sec:pick-section-line
;;; 用途: 拾取剖面线（仅接受 LWPOLYLINE 或 LINE），空选/右键返回 nil
(defun sec:pick-section-line (/ done entp obj obj-name result)
  (setq done nil result nil)
  (while (not done)
    (setq entp (entsel "\n拾取剖面线（直线或多段线，回车取消）："))
    (cond
      ((null entp)
       (setq done T result nil)
      )
      (T
       (setq obj (sec:try-val 'vlax-ename->vla-object (list (car entp))))
       (setq obj-name (if obj (sec:try-val 'vla-get-objectname (list obj)) nil))
       (if (sec:in-list-p obj-name '("AcDbPolyline" "AcDbLine"))
         (setq done T result (list entp obj obj-name))
         (prompt "\n[提示] 所选对象不是二维多段线或直线，请重新拾取。")
       )
      )
    )
  )
  result
)

;;; 函数: sec:extract-text-str
;;; 用途: 提取 TEXT/MTEXT 文本并清理格式
(defun sec:extract-text-str (obj obj-name / raw-txt)
  (setq raw-txt (sec:try-val 'vla-get-TextString (list obj)))
  (cond
    ((= obj-name "AcDbText")
     (if raw-txt raw-txt "")
    )
    ((= obj-name "AcDbMText")
     (sec:clean-mtext (if raw-txt raw-txt ""))
    )
    (T "")
  )
)

;;; 函数: sec:get-text-center
;;; 用途: 获取文字对象的包围盒中心点（失败时回退到插入点）
(defun sec:get-text-center (obj / bb-res min-pt max-pt ins-var ins-pt)
  (setq bb-res (sec:try 'vla-GetBoundingBox (list obj 'min-pt 'max-pt)))
  (if (and (car bb-res) min-pt max-pt)
    (progn
      (setq min-pt (vlax-safearray->list min-pt)
            max-pt (vlax-safearray->list max-pt)
      )
      (list (/ (+ (car min-pt) (car max-pt)) 2.0)
            (/ (+ (cadr min-pt) (cadr max-pt)) 2.0))
    )
    (progn
      (setq ins-var (sec:try-val 'vla-get-InsertionPoint (list obj)))
      (if ins-var
        (progn
          (setq ins-pt (vlax-safearray->list (vlax-variant-value ins-var)))
          (list (car ins-pt) (cadr ins-pt))
        )
        '(0.0 0.0)
      )
    )
  )
)

;;; 函数: sec:pick-section-name
;;; 用途: 拾取剖面名称文字（支持 TEXT 与 MTEXT），空选/右键返回 nil
(defun sec:pick-section-name (/ done entp obj obj-name result)
  (setq done nil result nil)
  (while (not done)
    (setq entp (entsel "\n拾取剖面名称文字（回车取消）："))
    (cond
      ((null entp)
       (setq done T result nil)
      )
      (T
       (setq obj (sec:try-val 'vlax-ename->vla-object (list (car entp))))
       (setq obj-name (if obj (sec:try-val 'vla-get-objectname (list obj)) nil))
       (if (sec:in-list-p obj-name '("AcDbText" "AcDbMText"))
         (setq done T result (strcat "Section-" (sec:extract-text-str obj obj-name)))
         (prompt "\n[提示] 所选对象不是文字（TEXT/MTEXT），请重新拾取。")
       )
      )
    )
  )
  result
)

;;; 函数: sec:ensure-layer-cache
;;; 用途: 确保 *sec-layer-list* 已初始化，未选取返回 nil
(defun sec:ensure-layer-cache ()
  (if (not *sec-layer-list*)
    (progn
      (setq *sec-layer-list* (sec:pick-terrain-layers))
      (if (not *sec-layer-list*)
        (progn
          (prompt "\n[取消] 未选择任何地形线，操作已中止。")
          nil
        )
        (progn
          (princ "\n已缓存地形线图层: ")
          (princ *sec-layer-list*)
          T
        )
      )
    )
    T
  )
)

;;; ----------------------------------------------------------------------------
;;; 单条剖切执行体（供 c:sec 调用）
;;; ----------------------------------------------------------------------------
(defun sec:run-single (mspace / ok pick-res entp lineobj obj-name namestr
                                origin-pt xzero yzero hxscale prep-res line-data
                                comp-res pmlist min-bar max-bar total-len extrap-status)
  (setq ok      T
        hxscale 1.0
  )

  (if (not (sec:ensure-layer-cache))
    (setq ok nil)
  )

  (if ok
    (progn
      (command "._ucs" "_w")
      (setq *sec-ucs-changed* T)
      (setq pick-res (sec:pick-section-line))
      (if (null pick-res)
        (progn
          (prompt "\n[取消] 未拾取剖面线，操作已中止。")
          (setq ok nil)
        )
        (setq entp     (nth 0 pick-res)
              lineobj  (nth 1 pick-res)
              obj-name (nth 2 pick-res)
        )
      )
    )
  )

  (if ok
    (progn
      (setq namestr (sec:pick-section-name))
      (if (null namestr)
        (progn
          (prompt "\n[取消] 未拾取剖面名称，操作已中止。")
          (setq ok nil)
        )
      )
    )
  )

  (if ok
    (progn
      (setq origin-pt (getpoint "\n拾取绘制剖面图的原点位置（回车取消）："))
      (if (null origin-pt)
        (progn
          (prompt "\n[取消] 未指定绘制原点，操作已中止。")
          (setq ok nil)
        )
        (setq xzero (car origin-pt)
              yzero (cadr origin-pt)
        )
      )
    )
  )

  (if ok
    (progn
      (setq prep-res (sec:prepare-work-line mspace (car entp) lineobj obj-name (cadr entp)))
      (if (not (car prep-res))
        (progn
          (prompt (strcat "\n[失败] " (cadr prep-res)))
          (setq ok nil)
        )
        (progn
          (setq line-data (cadr prep-res)
                *sec-active-lines* (list line-data)
          )
          (setq comp-res (sec:compute-section-profile line-data hxscale T))
          (sec:release-work-line line-data)
          (setq *sec-active-lines* nil)
          (if (not (car comp-res))
            (progn
              (prompt (strcat "\n[提示] " (cadr comp-res)))
              (setq ok nil)
            )
            (progn
              (setq pmlist        (nth 1 comp-res)
                    min-bar       (nth 2 comp-res)
                    max-bar       (nth 3 comp-res)
                    total-len     (nth 4 comp-res)
                    extrap-status (nth 5 comp-res)
              )
              (if (= extrap-status 'single-point)
                (prompt "\n[提示] 仅检测到 1 个有效交点，无法进行坡度线性外推，已按单点高程平延绘制。")
              )
              (setq *sec-needs-rollback* T)
              (if (sec:draw-section-profile mspace pmlist min-bar max-bar total-len xzero yzero namestr)
                (progn
                  (setq *sec-needs-rollback* nil)
                  (prompt (strcat "\n[完成] 已生成剖面: " namestr))
                )
                (progn
                  (prompt "\n[失败] 绘制剖面图形失败，已安全回滚。")
                  (setq ok nil)
                )
              )
            )
          )
        )
      )
    )
  )
  ok
)

;;; ----------------------------------------------------------------------------
;;; 批量剖切辅助与执行体（供 c:msec 调用）
;;; ----------------------------------------------------------------------------

;;; 函数: sec:pair-texts-to-lines
;;; 用途: 将框选到的文字按 1对1 最近空间距离配对到剖面线
(defun sec:pair-texts-to-lines (line-items text-items / pairs li ti l-item t-item
                                                        d used-l used-t result-map pair)
  (setq pairs nil
        li    0
  )
  (foreach l-item line-items
    (setq ti 0)
    (foreach t-item text-items
      (setq d     (sec:pt-to-poly-dist (cdr (assoc 'center t-item)) (cdr (assoc 'corslst l-item)))
            pairs (cons (list d li ti) pairs)
            ti    (1+ ti)
      )
    )
    (setq li (1+ li))
  )
  (setq pairs      (vl-sort pairs (function (lambda (a b) (< (car a) (car b)))))
        used-l     nil
        used-t     nil
        result-map nil
  )
  (foreach pair pairs
    (setq li (nth 1 pair)
          ti (nth 2 pair)
    )
    (if (and (not (member li used-l)) (not (member ti used-t)))
      (setq used-l     (cons li used-l)
            used-t     (cons ti used-t)
            result-map (cons (cons li (cdr (assoc 'text (nth ti text-items)))) result-map)
      )
    )
  )
  result-map
)

;;; 函数: sec:poly-midpoint
;;; 用途: 计算折线顶点的空间包围中心 (mid-x mid-y) 用于无名项空间排序
(defun sec:poly-midpoint (corslst / minx maxx miny maxy pt)
  (setq minx (car (car corslst))
        maxx minx
        miny (cadr (car corslst))
        maxy miny
  )
  (foreach pt (cdr corslst)
    (setq minx (min minx (car pt))
          maxx (max maxx (car pt))
          miny (min miny (cadr pt))
          maxy (max maxy (cadr pt))
    )
  )
  (list (/ (+ minx maxx) 2.0) (/ (+ miny maxy) 2.0))
)

;;; 函数: sec:run-batch
;;; 用途: 批量框选剖面线与名称文字，计算并自上而下按净间距排列绘制
(defun sec:run-batch (mspace / ok ss ss-len i ent obj obj-name lyr
                               raw-lines raw-lines-terrain text-items filtered-cnt
                               line-records l-rec prep-res l-data mid-pt
                               pair-map idx txt-val has-name batch-items
                               used-names auto-num cand-name item
                               origin-pt xzero cur-top-y gap-in gap hxscale
                               computed-list raw-collected all-elevs batch-dh skip-msgs comp-res col-res
                               pmlist min-bar max-bar total-len extrap-status pt
                               scale-h yzero succ-cnt single-cnt msg)
  (setq ok      T
        hxscale 1.0
  )

  (if (not (sec:ensure-layer-cache))
    (setq ok nil)
  )

  ;; 1. 切换至世界坐标系 (WCS) 并框选剖面线及文字
  (if ok
    (progn
      (command "._ucs" "_w")
      (setq *sec-ucs-changed* T)
      (prompt "\n请框选要批量剖切的剖面线（可同时框选旁边的 TEXT/MTEXT 名称文字）：")
      (setq ss (ssget '((0 . "LWPOLYLINE,LINE,TEXT,MTEXT"))))
      (if (or (null ss) (= 0 (sslength ss)))
        (progn
          (prompt "\n[取消] 未选择任何对象，操作已中止。")
          (setq ok nil)
        )
      )
    )
  )

  ;; 2. 分类选集：分离剖面线与文字，并过滤误框选的地形线图层对象
  (if ok
    (progn
      (setq ss-len            (sslength ss)
            i                 0
            raw-lines         nil
            raw-lines-terrain nil
            text-items        nil
      )
      (while (< i ss-len)
        (setq ent      (ssname ss i)
              obj      (sec:try-val 'vlax-ename->vla-object (list ent))
              obj-name (if obj (sec:try-val 'vla-get-objectname (list obj)) nil)
        )
        (cond
          ((sec:in-list-p obj-name '("AcDbPolyline" "AcDbLine"))
           (setq lyr (sec:try-val 'vla-get-layer (list obj)))
           (if (and lyr (sec:in-list-p lyr *sec-layer-list*))
             (setq raw-lines-terrain (append raw-lines-terrain (list (list ent obj obj-name i))))
             (setq raw-lines (append raw-lines (list (list ent obj obj-name i))))
           )
          )
          ((sec:in-list-p obj-name '("AcDbText" "AcDbMText"))
           (setq txt-val (vl-string-trim " \t\r\n" (sec:extract-text-str obj obj-name)))
           (if (/= txt-val "")
             (setq text-items (append text-items
                                      (list (list (cons 'text txt-val)
                                                  (cons 'center (sec:get-text-center obj))))))
           )
          )
        )
        (setq i (1+ i))
      )
      (cond
        ((and raw-lines raw-lines-terrain)
         (setq filtered-cnt (length raw-lines-terrain))
         (prompt (strcat "\n[提示] 已自动忽略框选中的 " (itoa filtered-cnt) " 条地形线图层对象。"))
        )
        ((and (null raw-lines) raw-lines-terrain)
         ;; 若全部选中线都在地形线图层上，仍允许作为剖面线尝试（并提示）
         (setq raw-lines raw-lines-terrain)
         (prompt "\n[提示] 所选剖面线与地形线位于同一图层，将自动排除当前剖面线自身后求交。")
        )
      )
      (if (null raw-lines)
        (progn
          (prompt "\n[提示] 未选中任何有效剖面线（直线或二维多段线），操作已中止。")
          (setq ok nil)
        )
      )
    )
  )

  ;; 3. 输入原点与竖直净间距
  (if ok
    (progn
      (setq origin-pt (getpoint "\n拾取第一个剖面图左下角绘制原点（回车取消）："))
      (if (null origin-pt)
        (progn
          (prompt "\n[取消] 未指定绘制原点，操作已中止。")
          (setq ok nil)
        )
        (setq xzero     (car origin-pt)
              cur-top-y (cadr origin-pt)
        )
      )
    )
  )

  (if ok
    (progn
      (initget 4) ;; 禁止输入负数
      (setq gap-in (getreal "\n请输入相邻剖面图之间的竖直净间距 <20.0>："))
      (setq gap (if gap-in gap-in 20.0))
    )
  )

  ;; 4. 准备剖面线几何并完成文字配对、自然排序与补号
  (if ok
    (progn
      (setq line-records nil
            skip-msgs    nil
      )
      (foreach l-rec raw-lines
        (setq prep-res (sec:prepare-work-line mspace
                                              (nth 0 l-rec)
                                              (nth 1 l-rec)
                                              (nth 2 l-rec)
                                              nil))
        (if (car prep-res)
          (progn
            (setq l-data       (cadr prep-res)
                  mid-pt       (sec:poly-midpoint (cdr (assoc 'corslst l-data)))
                  line-records (append line-records
                                       (list (append l-data
                                                     (list (cons 'orig-idx (nth 3 l-rec))
                                                           (cons 'mid-x (car mid-pt))
                                                           (cons 'mid-y (cadr mid-pt))))))
            )
          )
          (setq skip-msgs (append skip-msgs (list (strcat "选定图元#" (itoa (1+ (nth 3 l-rec))) ": " (cadr prep-res)))))
        )
      )

      ;; 注册所有活动工作线到全局清理列表，确保中途 ESC 也能清理临时多段线
      (setq *sec-active-lines* line-records)

      (if (null line-records)
        (progn
          (prompt "\n[失败] 所选剖面线均无法解析。")
          (setq ok nil)
        )
        (progn
          ;; 执行文字与剖面线 1 对 1 最近匹配
          (setq pair-map    (sec:pair-texts-to-lines line-records text-items)
                batch-items nil
                idx         0
          )
          (foreach l-data line-records
            (setq txt-val  (cdr (assoc idx pair-map))
                  has-name (and txt-val (/= (vl-string-trim " \t\r\n" txt-val) ""))
                  batch-items (append batch-items
                                      (list (append l-data
                                                    (list (cons 'has-name has-name)
                                                          (cons 'raw-name (if has-name txt-val ""))))))
                  idx (1+ idx)
            )
          )

          ;; 排序：有名称者按自然排序；无名称者随后按北->南、西->东排序
          (setq batch-items (vl-sort batch-items 'sec:batch-item-less-p))

          ;; 收集已命名项并依次为未命名项分配不冲突的 Section-1, Section-2...
          (setq used-names nil)
          (foreach item batch-items
            (if (cdr (assoc 'has-name item))
              (setq used-names (cons (strcase (cdr (assoc 'raw-name item))) used-names))
            )
          )
          (setq auto-num 1
                line-records nil
          )
          (foreach item batch-items
            (if (cdr (assoc 'has-name item))
              (setq cand-name (strcat "Section-" (cdr (assoc 'raw-name item))))
              (progn
                (while (member (itoa auto-num) used-names)
                  (setq auto-num (1+ auto-num))
                )
                (setq cand-name  (strcat "Section-" (itoa auto-num))
                      used-names (cons (itoa auto-num) used-names)
                      auto-num   (1+ auto-num)
                )
              )
            )
            (setq line-records (append line-records (list (cons (cons 'namestr cand-name) item))))
          )
        )
      )
    )
  )

  ;; 5. 统一缩放一次全图，批量收集所有剖面交点，统计整批等高距并完成外推
  (if ok
    (progn
      (command "._zoom" "_e")
      (setq *sec-zoomed* T)
      (setq raw-collected nil
            all-elevs     nil
      )
      (foreach item line-records
        (setq col-res (sec:collect-section-points item hxscale nil))
        (sec:release-work-line item)
        (if (car col-res)
          (progn
            (setq pmlist (nth 1 col-res))
            (foreach pt pmlist
              (setq all-elevs (cons (cadr pt) all-elevs))
            )
            (setq raw-collected (append raw-collected
                                        (list (list (cons 'namestr (cdr (assoc 'namestr item)))
                                                    (cons 'pmlist pmlist)
                                                    (cons 'total-len (nth 2 col-res))))))
          )
          (setq skip-msgs (append skip-msgs (list (strcat (cdr (assoc 'namestr item)) ": " (cadr col-res)))))
        )
      )
      (setq *sec-active-lines* nil)
      (command "._zoom" "_p")
      (setq *sec-zoomed* nil)

      ;; 统一推断整批最小正高差作为等高距兜底，然后执行带约束的起终点外推
      (setq batch-dh      (sec:infer-contour-interval all-elevs)
            computed-list nil
            single-cnt    0
      )
      (foreach item raw-collected
        (setq comp-res (sec:finalize-section-profile (cdr (assoc 'pmlist item))
                                                    (cdr (assoc 'total-len item))
                                                    batch-dh))
        (if (car comp-res)
          (progn
            (if (= (nth 5 comp-res) 'single-point)
              (setq single-cnt (1+ single-cnt))
            )
            (setq computed-list (append computed-list
                                        (list (list (cons 'namestr (cdr (assoc 'namestr item)))
                                                    (cons 'pmlist (nth 1 comp-res))
                                                    (cons 'min-bar (nth 2 comp-res))
                                                    (cons 'max-bar (nth 3 comp-res))
                                                    (cons 'total-len (nth 4 comp-res))))))
          )
          (setq skip-msgs (append skip-msgs (list (strcat (cdr (assoc 'namestr item)) ": " (cadr comp-res)))))
        )
      )

      (if (null computed-list)
        (progn
          (prompt "\n[提示] 批量剖切未生成任何有效剖面，请检查地形线图层和高程设置。")
          (foreach msg skip-msgs (prompt (strcat "\n  - 跳过 " msg)))
          (setq ok nil)
        )
      )
    )
  )

  ;; 6. 自上而下按净间距逐个绘制剖面图
  (if ok
    (progn
      (setq *sec-needs-rollback* T
            succ-cnt 0
      )
      (foreach item computed-list
        (setq pmlist    (cdr (assoc 'pmlist item))
              min-bar   (cdr (assoc 'min-bar item))
              max-bar   (cdr (assoc 'max-bar item))
              total-len (cdr (assoc 'total-len item))
              scale-h   (- max-bar min-bar)
        )
        ;; 第 1 个剖面左下角即拾取原点；后续剖面左下角 = 上一剖面底边 - 净间距 - 当前标尺总高
        (if (= succ-cnt 0)
          (setq yzero cur-top-y)
          (setq yzero (- cur-top-y gap scale-h))
        )
        (if (sec:draw-section-profile mspace
                                      pmlist
                                      min-bar
                                      max-bar
                                      total-len
                                      xzero
                                      yzero
                                      (cdr (assoc 'namestr item)))
          (progn
            (setq succ-cnt  (1+ succ-cnt)
                  cur-top-y yzero
            )
          )
          (setq skip-msgs (append skip-msgs (list (strcat (cdr (assoc 'namestr item)) ": 绘制图形对象失败"))))
        )
      )
      (setq *sec-needs-rollback* nil)

      (prompt (strcat "\n[批量完成] 成功生成 " (itoa succ-cnt) " 个剖面图"
                      (if skip-msgs (strcat "，跳过 " (itoa (length skip-msgs)) " 条") "")
                      "。"))
      (if (> single-cnt 0)
        (prompt (strcat "\n[提示] 其中有 " (itoa single-cnt) " 条仅检测到 1 个交点，已按单点高程平延绘制。"))
      )
      (foreach msg skip-msgs
        (prompt (strcat "\n  - 跳过 " msg))
      )
    )
  )

  ok
)

;;; ----------------------------------------------------------------------------
;;; 通用命令事务外壳（统一包裹 *error* + vl-catch-all-apply + UNDO 回滚）
;;; ----------------------------------------------------------------------------
(defun sec:exec-command (runner-sym / *error* sec:cleanup old-cmdecho old-osmode old-dimzin
                                      acad-obj doc mspace run-res)
  (setq *sec-ucs-changed*    nil
        *sec-zoomed*         nil
        *sec-active-lines*   nil
        *sec-undo-open*      nil
        *sec-needs-rollback* nil
  )

  (defun sec:cleanup (is-abort / l-item)
    ;; 清理所有尚未释放的临时多段线或恢复原高程
    (if *sec-active-lines*
      (progn
        (foreach l-item *sec-active-lines*
          (sec:release-work-line l-item)
        )
        (setq *sec-active-lines* nil)
      )
    )
    ;; 若在 zoom e 状态中止，先恢复视图
    (if *sec-zoomed*
      (progn
        (sec:try '(lambda () (command "._zoom" "_p")) nil)
        (setq *sec-zoomed* nil)
      )
    )
    ;; 恢复上一个坐标系
    (if *sec-ucs-changed*
      (progn
        (sec:try '(lambda () (command "._ucs" "_p")) nil)
        (setq *sec-ucs-changed* nil)
      )
    )
    ;; 关闭 UNDO 编组并在需要时整组回滚
    (if *sec-undo-open*
      (progn
        (sec:try '(lambda () (command "._undo" "_end")) nil)
        (setq *sec-undo-open* nil)
        (if (and is-abort *sec-needs-rollback*)
          (sec:try '(lambda () (command "._u")) nil)
        )
      )
    )
    ;; 恢复系统变量
    (if old-osmode  (setvar "OSMODE" old-osmode))
    (if old-dimzin  (setvar "DIMZIN" old-dimzin))
    (if old-cmdecho (setvar "CMDECHO" old-cmdecho))
  )

  (defun *error* (msg / )
    (cond
      ((null msg))
      ((wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*")
       (prompt "\n[取消] 已安全退出并恢复绘图环境。")
      )
      (T
       (prompt (strcat "\n[安全中止] 操作未完成（已自动恢复现场）: " msg))
      )
    )
    (sec:cleanup T)
    (princ)
  )

  (setq old-cmdecho (getvar "CMDECHO")
        old-osmode  (getvar "OSMODE")
        old-dimzin  (getvar "DIMZIN")
  )
  (setvar "CMDECHO" 0)
  (setvar "DIMZIN" 1)

  (sec:try '(lambda () (command "._undo" "_begin")) nil)
  (setq *sec-undo-open* T)

  (setq acad-obj (sec:try-val 'vlax-get-acad-object nil)
        doc      (if acad-obj (sec:try-val 'vla-get-activedocument (list acad-obj)) nil)
        mspace   (if doc (sec:try-val 'vla-get-modelspace (list doc)) nil)
  )

  (if (or (null acad-obj) (null doc) (null mspace))
    (progn
      (prompt "\n[失败] 无法获取当前 CAD 文档对象，操作已安全中止。")
      (sec:cleanup T)
    )
    (progn
      (setq run-res (sec:try runner-sym (list mspace)))
      (if (car run-res)
        (sec:cleanup (not (cdr run-res)))
        (progn
          (prompt (strcat "\n[安全中止] 发生未预期异常，已自动回滚: " (cdr run-res)))
          (sec:cleanup T)
        )
      )
    )
  )
  (princ)
)

;;; ----------------------------------------------------------------------------
;;; 对外命令入口: SEC / MSEC / CSEC
;;; ----------------------------------------------------------------------------

;;; 命令 SEC: 单条剖面线切剖面
(defun c:sec ()
  (sec:exec-command 'sec:run-single)
)

;;; 命令 MSEC: 批量剖切（支持同时框选文字自动配对、自上而下按净间距排列）
(defun c:msec ()
  (sec:exec-command 'sec:run-batch)
)

;;; 命令 CSEC: 清除缓存的地形线图层列表
(defun c:csec ()
  (setq *sec-layer-list* nil)
  (prompt "\n已清除地形线图层缓存，下次执行 SEC/MSEC 时将重新提示选择图层。")
  (princ)
)

(prompt "\n[section.lsp] 已加载。命令: SEC(单条剖切) | MSEC(批量剖切) | CSEC(重置地形图层)。")
(princ)
