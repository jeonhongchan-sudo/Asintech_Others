;;; ==========================================================================
;;; [EJ_KR] 전기관로 제원 관리 및 단면 자동 작도 시스템
;;; 지원 환경: AutoCAD Map 3D 2000 이상
;;;
;;; [명령어 가이드]
;;; 1. EJ (EJ Entry) : 전기관로 제원 입력, 단면(사각테두리+원+해치) 작도 및 OD 저장
;;;    - 3단 x 10열 격자에서 원하는 칸 클릭 -> 관경(mm) 입력 및 공수(해치) 체크
;;;    - 배열에 따른 보정값(가로X세로) 및 공수수 자동 계산
;;;    - 인출선(시작점, 꺽임점) 및 단면 위치 지정 후 자동 작도
;;; ==========================================================================

(vl-load-com)

;; XData 애플리케이션 등록
(if (not (tblsearch "APPID" "EJ_LINK")) (regapp "EJ_LINK"))

;; --- 전역 변수: 마지막 입력값 저장 ---
(if (not *ej:settings*)
  (setq *ej:settings*
    (list
      '("sulchi"  . "2026")
      '("mat_idx" . "0")      ; 0:ELP, 1:PE, 2:SP, 3:HP, 4:PVC
      '("simdo"   . "")       ; 심도 (예: 0.7)
      '("txt_ht"  . "1.0")
      '("txt_st"  . "ghs")
    )
  )
)

;; --- 3단 x 10열 빈 격자 생성 헬퍼 ---
;; 각 셀은 (관경 . 해치여부) 형태, 빈 칸은 (0 . nil)
(defun ej:make_empty_grid (/ r c row grid)
  (setq grid nil r 0)
  (repeat 3
    (setq row nil c 0)
    (repeat 10
      (setq row (append row (list (cons 0 nil))))
      (setq c (1+ c))
    )
    (setq grid (append grid (list row)))
    (setq r (1+ r))
  )
  grid
)

;; --- 설정값 가져오기/저장 헬퍼 ---
(defun ej:get_setting (key / val)
  (setq val (if *ej:settings* (cdr (assoc key *ej:settings*)) nil))
  (cond
    ((and val (/= val "")) val)
    ((= key "sulchi") "2026")
    ((= key "mat_idx") "0")
    ((= key "txt_ht") "1.0")
    ((= key "txt_st") "ghs")
    (t "")
  )
)

(defun ej:set_setting (key val / pair)
  (if (setq pair (assoc key *ej:settings*))
    (setq *ej:settings* (subst (cons key val) pair *ej:settings*))
    (setq *ej:settings* (cons (cons key val) *ej:settings*))
  )
)

;; --- Object Data 테이블 확인 및 생성 ---
(defun ej:check_table (/ tableName tableDef)
  (setq tableName "EJ_DATA")
  (if (and ade_odtablelist (null (member (strcase tableName) (mapcar 'strcase (ade_odtablelist)))))
    (progn
      (princ (strcat "\n[" tableName "] Object Data 테이블을 생성 중..."))
      (setq tableDef
        (list
          (cons "TableName" tableName)
          (cons "TableDesc" "전기관로 데이터")
          (cons "Columns"
            (list
              (list (cons "ColName" "YEAR")   (cons "ColDesc" "매설년도") (cons "ColType" "Character") (cons "DefaultVal" ""))
              (list (cons "ColName" "MAT")    (cons "ColDesc" "관종")     (cons "ColType" "Character") (cons "DefaultVal" ""))
              (list (cons "ColName" "PIPE")   (cons "ColDesc" "관경배열") (cons "ColType" "Character") (cons "DefaultVal" ""))
              (list (cons "ColName" "CORR")   (cons "ColDesc" "보정값")   (cons "ColType" "Character") (cons "DefaultVal" ""))
              (list (cons "ColName" "DEPTH")  (cons "ColDesc" "심도")     (cons "ColType" "Character") (cons "DefaultVal" ""))
              (list (cons "ColName" "LEN")    (cons "ColDesc" "연장")     (cons "ColType" "Real")      (cons "DefaultVal" 0.0))
              (list (cons "ColName" "SPEC")   (cons "ColDesc" "전체제원") (cons "ColType" "Character") (cons "DefaultVal" ""))
            )
          )
        )
      )
      (if (ade_oddefinetab tableDef) (princ "\n테이블 생성 완료.") (princ "\n테이블 생성 실패."))
    )
  )
  t
)

;; --- 폴리라인 연장 계산 ---
(defun ej:pl_dist (na / n a lst totallen stflag spt ept)
  (setq n 0 totallen 0.0 stflag "0" lst (entget na))
  (repeat (length lst)
    (setq a (nth n lst))
    (if (equal 10 (car a))
      (if (= stflag "0")
        (progn (setq spt (cdr a)) (setq stflag "1"))
        (progn (setq ept (cdr a)) (setq totallen (+ totallen (distance spt ept))) (setq spt ept))
      )
    )
    (setq n (1+ n))
  )
  totallen
)

;; --- 선택한 선형 위에 놓인 텍스트에서 심도 숫자를 찾아 평균 계산 ---
(defun eq_ch2_digit (ch)
  (and (>= (ascii ch) 48) (<= (ascii ch) 57))
)

(defun ej:format_length (length_value precision)
  (setq length_value
    (cond
      ((numberp length_value) length_value)
      ((and length_value (/= (vl-string-trim " " length_value) ""))
       (atof length_value))
      (t 0.0)))
  (if (= precision 1)
    (progn
      (setq length_value (rtos length_value 2 1))
      (if (null (vl-string-search "." length_value))
        (strcat length_value ".0")
        length_value))
    (rtos length_value 2 0))
)

(defun ej:format_depth (depth)
  (cond
    ((numberp depth)
     (setq depth (rtos depth 2 1))
     (if (null (vl-string-search "." depth))
       (strcat depth ".0")
       depth))
    ((= (type depth) 'STR)
     (setq depth (vl-string-trim " " depth))
     (if (/= depth "")
       (progn
         (if (= (strcase (substr depth 1 1)) "D")
           (setq depth (substr depth 2))
         )
         (setq depth (rtos (atof depth) 2 1))
         (if (null (vl-string-search "." depth))
           (strcat depth ".0")
           depth))
       ""))
    (t "")
  )
)

(defun ej:extract_depth (str / len i ch dot_count valid val)
  ;; 사용자가 직접 선택한 경우 D 접두사만 제거한 뒤 일반 실수로 해석한다.
  (if str
    (progn
      (setq str (vl-string-trim " \t\n\r" str)
            len (strlen str))
      (if (and (> len 0)
               (= (strcase (substr str 1 1)) "D"))
        (setq str (substr str 2)
              len (strlen str))
      )
      (setq dot_count 0 valid (and (> len 0) t) i 1)
      (while (<= i len)
        (setq ch (substr str i 1))
        (cond
          ((eq_ch2_digit ch))
          ((= ch ".")
           (setq dot_count (1+ dot_count))
           (if (> dot_count 1) (setq valid nil)))
          (t (setq valid nil))
        )
        (setq i (1+ i))
      )
      (if valid
        (progn
          (setq val (atof str))
          (if (or (= str "") (= str "."))
            nil
            val
          )
        )
        nil
      )
    )
    nil
  )
)

(defun ej:text_insert_point (ent / data type)
  (setq data (entget ent)
        type (cdr (assoc 0 data)))
  (cond
    ((= type "TEXT") (cdr (assoc 10 data)))
    ((= type "MTEXT") (cdr (assoc 10 data)))
    (t nil)
  )
)

(defun ej:get_text_value (ent / data str type)
  (setq data (entget ent)
        type (cdr (assoc 0 data)))
  (cond
    ((= type "TEXT") (setq str (cdr (assoc 1 data))))
    (t (setq str nil))
  )
  (if str (ej:extract_depth str) nil)
)

(defun ej:point_on_polyline (poly_ent pt / obj close_pt dist tol)
  ;; 소수점 3자리 좌표를 기준으로 선형 위에서만 심도 노드를 인정한다.
  (setq tol 0.001)
  (if (vl-catch-all-error-p
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list poly_ent))))
    nil
    (if (vl-catch-all-error-p
          (setq close_pt (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list obj (vlax-3d-point pt)))))
      nil
      (progn
        (setq close_pt (vlax-safearray->list (vlax-variant-value close_pt))
              dist (distance (list (car pt) (cadr pt) (if (caddr pt) (caddr pt) 0.0))
                             (list (car close_pt) (cadr close_pt) (if (caddr close_pt) (caddr close_pt) 0.0))))
        (<= dist tol)
      )
    )
  )
)

(defun ej:text_on_polyline (poly_ent text_ent / data box candidates pt1 pt2)
  (setq data (entget text_ent)
        candidates nil)

  ;; TEXT는 좌측/하단 기준점인 group 10을 사용하고,
  ;; 정렬점 group 11도 후보에 포함한다.
  (foreach code '(10 11)
    (setq pt1 (cdr (assoc code data)))
    (if pt1 (setq candidates (append candidates (list pt1))))
  )

  ;; 좌측/하단 기준점 기준의 실제 문자 외곽 범위도 선형 일치 후보로 검사한다.
  (setq box (textbox data))
  (if box
    (foreach pt1 box
      (if pt1 (setq candidates (append candidates (list pt1))))
    )
  )

  (setq pt1 nil)
  (foreach pt2 candidates
    (if (ej:point_on_polyline poly_ent pt2)
      (setq pt1 t)
    )
  )
  pt1
)

(defun ej:get_polyline_average_depth (poly_ent / ss ent idx text_ent pt val sum cnt type)
  (setq sum 0.0 cnt 0)
  (foreach type '("TEXT" "MTEXT")
    (setq ss (ssget "X" (list (cons 0 type))))
    (if ss
      (progn
        (setq idx 0)
        (repeat (sslength ss)
          (setq text_ent (ssname ss idx)
                pt (ej:text_insert_point text_ent))
          (if (and pt (ej:text_on_polyline poly_ent text_ent)
                   (setq val (ej:get_text_value text_ent)))
            (setq sum (+ sum val) cnt (1+ cnt)))
          (setq idx (1+ idx))
        )
      )
    )
  )
  (if (> cnt 0)
    (rtos (/ sum (float cnt)) 2 2)
    nil
  )
)

;; --- 화면에서 심도 텍스트를 선택하여 산술평균 계산 ---
(defun ej:calculate_selected_depth (/ ss ent idx text_ent text_ent_data text_ent_str val sum cnt result selected_values val_text)
  (setq sum 0.0 cnt 0 selected_values "")
  (setq ss (ssget))
  (if ss
    (progn
      (setq idx 0)
      (repeat (sslength ss)
        (setq ent (ssname ss idx)
              text_ent ent)
        (if (and text_ent
                 (= (cdr (assoc 0 (entget text_ent))) "TEXT")
                 (setq text_ent_data (entget text_ent))
                 (setq text_ent_str (cdr (assoc 1 text_ent_data)))
                 text_ent_str)
          (progn
            (if (= (strcase (substr text_ent_str 1 1)) "D")
              (setq text_ent_str (substr text_ent_str 2))
            )
            (setq val (atof text_ent_str))
            (setq sum (+ sum val) cnt (1+ cnt)
                  val_text (ej:format_depth val)
                  selected_values
                  (strcat selected_values
                          (if (= selected_values "") "" ", ")
                          val_text))
            (princ (strcat "\n선택 심도: " selected_values))
          )
        )
        (setq idx (1+ idx))
      )
    )
  )
  (cond
    ((> cnt 0)
     (setq result (/ sum (float cnt)))
     (setq result (ej:format_depth result))
     (princ (strcat "\n평균 심도: " result))
     result)
    (t nil)
  )
)

;; --- 관종 및 관경별 보정값 테이블 ---
;; ELP/PE의 150mm는 사용자 요청에 따라 0.195 적용
(defun ej:get_corr_val (mat dia / tbl)
  (cond
    ((or (= mat "ELP") (= mat "PE"))
      (setq tbl '((30 . 0.04) (50 . 0.07) (75 . 0.10) (100 . 0.13) (125 . 0.16) (150 . 0.195) (175 . 0.23) (200 . 0.26)))
    )
    ((= mat "SP")
      (setq tbl '((30 . 0.04) (50 . 0.06) (75 . 0.09) (100 . 0.107) (125 . 0.132) (150 . 0.157) (175 . 0.183) (200 . 0.207) (250 . 0.260) (300 . 0.310)))
    )
    ((= mat "HP")
      (setq tbl '((150 . 0.202) (200 . 0.254) (250 . 0.306) (300 . 0.360) (350 . 0.414)))
    )
    ((= mat "PVC")
      (setq tbl '((100 . 0.11) (175 . 0.20) (200 . 0.23)))
    )
    (t (setq tbl nil))
  )
  (if (assoc dia tbl) (cdr (assoc dia tbl)) (/ dia 1000.0))
)

;; --- 리스트 n번째 요소 교체 ---
(defun ej:replace_nth (n val lst / i res)
  (setq i 0 res nil)
  (foreach item lst
    (setq res (append res (list (if (= i n) val item))))
    (setq i (1+ i))
  )
  res
)

;; --- 배열(3단 x 10열) 기반 보정값(가로 X 세로) 및 관경/공수 요약 계산 ---
;; cell: (dia . is_h) -> dia > 0: 관, dia < 0: 공백(abs dia), dia = 0: 빈칸
(defun ej:calc_layout (grid_rows mat / gap row clean_row non_empty_rows w_list h_list tot_w tot_h
                                       dia_counts p d is_h pair cur_cnt cur_h
                                       main_str sub_str sorted_dias)
  (setq gap 0.1)
  (setq non_empty_rows nil w_list nil h_list nil dia_counts nil)

  (foreach row grid_rows
    (setq clean_row (vl-remove-if '(lambda (p) (<= (car p) 0)) row))
    (if clean_row
      (progn
        (setq non_empty_rows (append non_empty_rows (list clean_row)))
        (setq w_list
          (append w_list
            (list (+ (apply '+ (mapcar '(lambda (p) (ej:get_corr_val mat (car p))) clean_row))
                     (* gap (1- (length clean_row)))))
          )
        )
        (setq h_list
          (append h_list
            (list (apply 'max (mapcar '(lambda (p) (ej:get_corr_val mat (car p))) clean_row)))
          )
        )
        ;; 관경별 (전체개수 . 공수(해치)개수) 집계
        (foreach p clean_row
          (setq d (car p) is_h (cdr p))
          (if (setq pair (assoc d dia_counts))
            (progn
              (setq cur_cnt (cadr pair) cur_h (cddr pair))
              (setq dia_counts
                (subst (cons d (cons (1+ cur_cnt) (if is_h (1+ cur_h) cur_h))) pair dia_counts)
              )
            )
            (setq dia_counts (cons (cons d (cons 1 (if is_h 1 0))) dia_counts))
          )
        )
      )
    )
  )

  (if non_empty_rows
    (progn
      (setq tot_w (apply 'max w_list))
      (setq tot_h (+ (apply '+ h_list) (* gap (1- (length non_empty_rows)))))
      (setq sorted_dias (vl-sort dia_counts '(lambda (a b) (> (car a) (car b)))))
      (setq main_str
        (strcat "%%c" (itoa (caar sorted_dias))
                "X" (itoa (cadar sorted_dias))
                "(" (itoa (cddar sorted_dias)) ")")
      )
      (setq sub_str "")
      (if (> (length sorted_dias) 1)
        (foreach item (cdr sorted_dias)
          (setq sub_str
            (strcat sub_str (if (= sub_str "") "" " ")
                    "%%c" (itoa (car item))
                    "X" (itoa (cadr item))
                    "(" (itoa (cddr item)) ")")
          )
        )
      )
      (list tot_w tot_h main_str sub_str non_empty_rows)
    )
    (list 0.0 0.0 "" "" nil)
  )
)

;; --- DCL 이미지 타일 실시간 단면 미리보기 ---
(defun ej:draw_preview_image (/ img_w img_h max_dia max_r r c cell dia is_h slot_size
                                row_heights row_max row_last_c row_w draw_w draw_h
                                scale ox oy x1 y1 x2 y2 cur_y row_h cx rad px py
                                seg ang1 ang2 ix1 iy1 ix2 iy2)
  (setq img_w (dimx_tile "sec_preview")
        img_h (dimy_tile "sec_preview"))
  (start_image "sec_preview")
  (fill_image 0 0 img_w img_h 0) ; 검정 배경

  (setq max_dia 0 max_r -1 r 0)
  (foreach row *ej:grid*
    (foreach cell row
      (setq dia (car cell))
      (if (/= dia 0)
        (progn
          (if (> r max_r) (setq max_r r))
          (if (> dia max_dia) (setq max_dia dia))
        )
      )
    )
    (setq r (1+ r))
  )

  (if (and (>= max_r 0) (> max_dia 0))
    (progn
      (setq slot_size (/ max_dia 100.0))
      (setq row_heights nil draw_w 0.0 draw_h 0.0 r 0)
      (while (<= r max_r)
        (setq row_max 0 row_last_c -1 c 0)
        (foreach cell (nth r *ej:grid*)
          (if (/= (car cell) 0)
            (progn
              (setq row_last_c c)
              (if (> (car cell) row_max) (setq row_max (car cell)))
            )
          )
          (setq c (1+ c))
        )
        (setq row_w 0.0 c 0)
        (while (<= c row_last_c)
          (setq dia (car (nth c (nth r *ej:grid*))))
          (setq row_w (+ row_w (cond ((> dia 0) (/ dia 100.0)) ((< dia 0) (abs dia)) (t slot_size))))
          (setq c (1+ c))
        )
        (if (> row_w draw_w) (setq draw_w row_w))
        (setq row_h (if (> row_max 0) (/ row_max 100.0) slot_size))
        (setq row_heights (append row_heights (list row_h)))
        (setq draw_h (+ draw_h row_h))
        (setq r (1+ r))
      )

      (if (and (> draw_w 0.0) (> draw_h 0.0))
        (progn
          (setq scale (min (/ (* img_w 0.85) draw_w) (/ (* img_h 0.80) draw_h)))
          (setq ox (/ (- img_w (* draw_w scale)) 2.0))
          (setq oy (/ (+ img_h (* draw_h scale)) 2.0)) ; 화면 Y는 아래가 +

          ;; 외곽 사각 테두리 (흰색 7)
          (setq x1 (fix ox) y1 (fix (- oy (* draw_h scale)))
                x2 (fix (+ ox (* draw_w scale))) y2 (fix oy))
          (vector_image x1 y1 x2 y1 7)
          (vector_image x2 y1 x2 y2 7)
          (vector_image x2 y2 x1 y2 7)
          (vector_image x1 y2 x1 y1 7)

          ;; 각 단 원 그리기 (16각형 근사, 공수 해치는 노란색/채움선)
          (setq cur_y 0.0 r 0)
          (while (<= r max_r)
            (setq row_h (nth r row_heights))
            (setq cx 0.0)
            (foreach cell (nth r *ej:grid*)
              (setq dia (car cell) is_h (cdr cell))
              (cond
                ((> dia 0)
                  (setq rad (/ (/ dia 100.0) 2.0))
                  (setq px (+ ox (* (+ cx rad) scale))
                        py (- oy (* (+ cur_y (/ row_h 2.0)) scale)))
                  (setq seg 0)
                  (repeat 16
                    (setq ang1 (* seg (/ (* 2.0 pi) 16.0))
                          ang2 (* (1+ seg) (/ (* 2.0 pi) 16.0)))
                    (setq ix1 (fix (+ px (* rad scale (cos ang1))))
                          iy1 (fix (- py (* rad scale (sin ang1))))
                          ix2 (fix (+ px (* rad scale (cos ang2))))
                          iy2 (fix (- py (* rad scale (sin ang2)))))
                    (vector_image ix1 iy1 ix2 iy2 (if is_h 2 7))
                    (setq seg (1+ seg))
                  )
                  (if is_h
                    (progn
                      (vector_image (fix (- px (* rad scale 0.6))) (fix (- py (* rad scale 0.6)))
                                    (fix (+ px (* rad scale 0.6))) (fix (+ py (* rad scale 0.6))) 2)
                      (vector_image (fix (- px (* rad scale 0.6))) (fix (+ py (* rad scale 0.6)))
                                    (fix (+ px (* rad scale 0.6))) (fix (- py (* rad scale 0.6))) 2)
                    )
                  )
                  (setq cx (+ cx (* rad 2.0)))
                )
                ((< dia 0) (setq cx (+ cx (abs dia))))
                (t (setq cx (+ cx slot_size)))
              )
            )
            (setq cur_y (+ cur_y row_h))
            (setq r (1+ r))
          )
        )
      )
    )
  )
  (end_image)
)

;; --- DCL 3x10 격자 및 미리보기 갱신 ---
(defun ej:update_grid_ui (/ r c key cell dia is_h mat res vis_str cell_lbl)
  (setq r 0)
  (repeat 3
    (setq c 0 vis_str "")
    (repeat 10
      (setq key (strcat "g_" (itoa r) "_" (itoa c)))
      (setq cell (nth c (nth r *ej:grid*)))
      (setq dia (car cell) is_h (cdr cell))
      (setq cell_lbl
        (cond
          ((> dia 0) (strcat (itoa dia) (if is_h "*" "")))
          ((< dia 0) (strcat "G" (rtos (abs dia) 2 2)))
          (t ".")
        )
      )
      (set_tile key cell_lbl)
      (setq vis_str (strcat vis_str (if (= cell_lbl ".") " [ . ] " (strcat " [" cell_lbl "] "))))
      (setq c (1+ c))
    )
    (set_tile (strcat "vis_" (itoa r)) vis_str)
    (setq r (1+ r))
  )
  (setq mat (nth (atoi (get_tile "mat_list")) '("ELP" "PE" "SP" "HP" "PVC")))
  (setq res (ej:calc_layout *ej:grid* mat))
  (if (> (car res) 0.0)
    (set_tile "preview_txt"
      (strcat (caddr res)
              (if (/= (cadddr res) "") (strcat " + " (cadddr res)) "")
              "  |  보정: " (rtos (car res) 2 2) "X" (rtos (cadr res) 2 2))
    )
    (set_tile "preview_txt" "각 칸을 클릭하여 관경 또는 공백을 입력하세요")
  )
  (ej:draw_preview_image)
)

;; --- 셀 클릭 시 관경(원) 또는 공백(간격) 입력 팝업 ---
(defun ej:edit_cell (r c / cell cur_dia cur_h sub_res is_gap new_val new_h row_lst)
  (setq cell (nth c (nth r *ej:grid*)))
  (setq cur_dia (car cell) cur_h (cdr cell))

  (if (new_dialog "ej_cell_dlg" *ej:dcl_id*)
    (progn
      (if (< cur_dia 0)
        (progn
          (set_tile "type_gap" "1")
          (set_tile "cell_val" (rtos (abs cur_dia) 2 2))
          (mode_tile "cell_hatch" 1)
        )
        (progn
          (set_tile "type_pipe" "1")
          (set_tile "cell_val" (if (> cur_dia 0) (itoa cur_dia) ""))
          (set_tile "cell_hatch" (if cur_h "1" "0"))
          (mode_tile "cell_hatch" 0)
        )
      )
      (mode_tile "cell_val" 2)
      (action_tile "type_pipe" "(mode_tile \"cell_hatch\" 0)(mode_tile \"cell_val\" 2)")
      (action_tile "type_gap"  "(set_tile \"cell_hatch\" \"0\")(mode_tile \"cell_hatch\" 1)(mode_tile \"cell_val\" 2)")
      (action_tile "btn_del" "(setq new_val 0 new_h nil)(done_dialog 2)")
      (action_tile "accept"
        "(setq is_gap (= (get_tile \"type_gap\") \"1\") new_val (atof (get_tile \"cell_val\")) new_h (= (get_tile \"cell_hatch\") \"1\"))(done_dialog 1)"
      )
      (setq sub_res (start_dialog))
      (if (= sub_res 1)
        (progn
          (if (<= new_val 0.0)
            (setq new_val 0 new_h nil)
            (if is_gap
              (setq new_val (- new_val) new_h nil)
              (setq new_val (fix new_val))
            )
          )
          (setq row_lst (ej:replace_nth c (cons new_val new_h) (nth r *ej:grid*)))
          (setq *ej:grid* (ej:replace_nth r row_lst *ej:grid*))
          (ej:update_grid_ui)
        )
      )
      (if (= sub_res 2)
        (progn
          (setq row_lst (ej:replace_nth c (cons 0 nil) (nth r *ej:grid*)))
          (setq *ej:grid* (ej:replace_nth r row_lst *ej:grid*))
          (ej:update_grid_ui)
        )
      )
    )
  )
)

;; --- 기준점(base) 기준 각도(ang) 회전 헬퍼 ---
(defun ej:rot_pt (pt base ang)
  (if (equal ang 0.0 1e-6)
    pt
    (polar base (+ ang (angle base pt)) (distance base pt))
  )
)

;; --- 마우스 위치 미리보기 임시 엔티티 관리 ---
(defun ej:preview_clear (/ ent)
  (foreach ent (if (boundp '*ej:preview_entities*) *ej:preview_entities* nil)
    (if (and ent (entget ent)) (entdel ent))
  )
  (setq *ej:preview_entities* nil)
)

(defun ej:preview_add (elist / ent)
  (setq ent (entmakex elist))
  (if ent (setq *ej:preview_entities* (append *ej:preview_entities* (list ent))))
  ent
)

;; --- 문자열 배치 계산 및 임시 텍스트 미리보기 ---
(defun ej:preview_text (pt1 pt2 ang dx jewon_display tht sub_pipe / is_horz dy x_gap text_width
                                        temp_text_elist text_bounding_box jullen pt3 x1 y1
                                        text_rot txt_pt prefix_box prefix_width sub_txt_pt style max_gap)
  (setq dx (- (car pt2) (car pt1)))
  (setq dy (- (cadr pt2) (cadr pt1)))
  (setq is_horz (or (equal ang 0.0 0.001) (equal ang pi 0.001) (equal ang (* pi 2.0) 0.001)))
  (setq style (getvar "TEXTSTYLE"))
  (setq temp_text_elist (list (cons 1 jewon_display) (cons 40 tht) (cons 7 style)))
  (setq text_bounding_box (textbox temp_text_elist))
  (setq text_width (abs (- (car (cadr text_bounding_box)) (car (car text_bounding_box)))))
  (setq x_gap (* tht 0.65))
  (if (and is_horz
           (or (and (>= dx 0) (< dy 0) (equal ang pi 0.001))
               (and (< dx 0) (< dy 0) (equal ang 0.0 0.001))))
    (progn
      (setq x_gap (+ (* tht 1.0) (/ (* tht 2.0 (abs dx)) (max 0.1 (abs dy)))))
      (setq max_gap (max (* text_width 1.5) (* tht 10.0)))
      (if (> x_gap max_gap) (setq x_gap max_gap))
    )
  )
  (setq jullen (if is_horz
                 (+ x_gap text_width (* tht 0.5))
                 (+ text_width (* tht 0.5))))
  (setq pt3 (polar pt2 ang jullen)
        x1 (car pt2) y1 (cadr pt2))
  (cond
    (is_horz
      (setq text_rot 0.0)
      (if (equal ang 0.0 0.001)
        (setq txt_pt (list (+ x1 x_gap) (+ y1 (* tht 0.65))))
        (setq txt_pt (list (- x1 x_gap text_width) (+ y1 (* tht 0.65))))
      )
    )
    (t
      (if (>= dx 0)
        (setq text_rot (* pi 1.5) txt_pt (list (+ x1 (* tht 0.65)) (max y1 (cadr pt3))))
        (setq text_rot (* pi 0.5) txt_pt (list (- x1 (* tht 0.65)) (min y1 (cadr pt3))))
      )
    )
  )
  (ej:preview_add
    (list (cons 0 "LINE") (cons 100 "AcDbEntity") (cons 100 "AcDbLine")
          (cons 10 pt1) (cons 11 pt2)))
  (ej:preview_add
    (list (cons 0 "LINE") (cons 100 "AcDbEntity") (cons 100 "AcDbLine")
          (cons 10 pt2) (cons 11 pt3)))
  (ej:preview_add
    (list (cons 0 "TEXT") (cons 8 "0")
          (cons 10 txt_pt) (cons 40 tht) (cons 1 jewon_display)
          (cons 50 text_rot) (cons 7 style) (cons 72 0)))
  (if (/= sub_pipe "")
    (progn
      (setq prefix_box (textbox (list (cons 1 (strcat sulchi_val "/" mat_txt "/")) (cons 40 tht) (cons 7 style))))
      (setq prefix_width (abs (- (car (cadr prefix_box)) (car (car prefix_box)))))
      (setq sub_txt_pt (polar (polar txt_pt text_rot (+ prefix_width (* tht 0.25))) (+ text_rot (/ pi 2.0)) (* tht 1.5)))
      (ej:preview_add
        (list (cons 0 "TEXT") (cons 8 "0")
              (cons 10 sub_txt_pt) (cons 40 tht) (cons 1 sub_pipe)
              (cons 50 text_rot) (cons 7 style) (cons 72 0)))
    )
  )
  (list pt3 txt_pt sub_txt_pt)
)

;; --- 단면 위치 미리보기: 사각테두리, 원, 인출선 및 제원 문자열 ---
(defun ej:preview_section (base_pt grid_rows sec_ang pt1 pt2 ang dx jewon_display tht sub_pipe / bx by max_dia max_r r c cell dia is_h
                                                     slot_size row_heights row_max row_last_c draw_w draw_h
                                                     cur_y row_h cx rad cpt p1 p2 p3 p4 near_pt cp)
  (ej:preview_clear)
  (setq bx (car base_pt) by (cadr base_pt)
        max_dia 0 max_r 0 r 0)
  (foreach row grid_rows
    (setq c 0)
    (foreach cell row
      (setq dia (car cell))
      (if (> dia 0)
        (progn
          (if (> dia max_dia) (setq max_dia dia))
          (if (> r max_r) (setq max_r r))
        )
      )
      (setq c (1+ c))
    )
    (setq r (1+ r))
  )
  (if (> max_dia 0)
    (progn
      (setq slot_size (/ max_dia 100.0)
            row_heights nil draw_w 0.0 draw_h 0.0 r 0)
      (while (<= r max_r)
        (setq row_max 0 row_last_c -1 c 0)
        (foreach cell (nth r grid_rows)
          (if (/= (car cell) 0)
            (progn
              (setq row_last_c c)
              (if (> (car cell) row_max) (setq row_max (car cell)))
            )
          )
          (setq c (1+ c))
        )
        (setq row_w 0.0 c 0)
        (while (<= c row_last_c)
          (setq dia (car (nth c (nth r grid_rows))))
          (setq row_w (+ row_w (cond ((> dia 0) (/ dia 100.0))
                                     ((< dia 0) (abs dia))
                                     (t slot_size))))
          (setq c (1+ c))
        )
        (if (> row_w draw_w) (setq draw_w row_w))
        (setq row_h (if (> row_max 0) (/ row_max 100.0) slot_size))
        (setq row_heights (append row_heights (list row_h)))
        (setq draw_h (+ draw_h row_h))
        (setq r (1+ r))
      )

      (setq p1 (ej:rot_pt (list bx by) base_pt sec_ang)
            p2 (ej:rot_pt (list (+ bx draw_w) by) base_pt sec_ang)
            p3 (ej:rot_pt (list (+ bx draw_w) (+ by draw_h)) base_pt sec_ang)
            p4 (ej:rot_pt (list bx (+ by draw_h)) base_pt sec_ang))

      (ej:preview_add
        (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline")
              (cons 90 4) (cons 70 1)
              (cons 10 p1) (cons 10 p2) (cons 10 p3) (cons 10 p4)))

      (setq cur_y by r 0)
      (while (<= r max_r)
        (setq row_h (nth r row_heights) cx bx)
        (foreach cell (nth r grid_rows)
          (setq dia (car cell))
          (if (> dia 0)
            (progn
              (setq rad (/ (/ dia 100.0) 2.0)
                    cpt (ej:rot_pt (list (+ cx rad) (+ cur_y (/ row_h 2.0))) base_pt sec_ang))
              (ej:preview_add
                (list (cons 0 "CIRCLE") (cons 100 "AcDbEntity")
                      (cons 100 "AcDbCircle") (cons 10 cpt) (cons 40 rad)))
              (setq cx (+ cx (* rad 2.0)))
            )
            (if (< dia 0)
              (setq cx (+ cx (abs dia)))
              (setq cx (+ cx slot_size))
            )
          )
        )
        (setq cur_y (+ cur_y row_h) r (1+ r))
      )

      (setq near_pt p1)
      (foreach cp (list p1 p2 p3 p4)
        (if (< (distance pt1 cp) (distance pt1 near_pt))
          (setq near_pt cp)
        )
      )
      (ej:preview_add
        (list (cons 0 "LINE") (cons 100 "AcDbEntity") (cons 100 "AcDbLine")
              (cons 10 pt1) (cons 11 near_pt)))
      (ej:preview_text pt1 pt2 ang dx jewon_display tht sub_pipe)
    )
  )
)

;; grread 좌표 선택 미리보기
(defun ej:rubber_point (prompt base_pt grid_rows sec_ang pt1 pt2 ang dx jewon_display tht sub_pipe / data mode pt)
  (princ prompt)
  (while (not pt)
    (setq data (grread t 15 0)
          mode (car data)
          data (cadr data))
    (cond
      ((= mode 3)
        (setq pt data))
      ((or (= mode 5) (= mode 25))
        (ej:preview_section data grid_rows sec_ang pt1 pt2 ang dx jewon_display tht sub_pipe))
      ((= mode 2)
        (cond
          ((= data 13) (setq pt base_pt))
          ((= data 32) (setq pt base_pt))
          ((or (= data 27) (= data 3)) (ej:preview_clear) (setq pt 'cancel))
        )
      )
    )
  )
  (ej:preview_clear)
  (if (= pt 'cancel) nil pt)
)

;; grread 인출선 꺾임점 및 문자열 미리보기
(defun ej:rubber_leader_point (prompt pt1 jewon_display tht sub_pipe / data mode pt dx)
  (princ prompt)
  (ej:preview_clear)
  (while (not pt)
    (setq data (grread t 15 0)
          mode (car data)
          data (cadr data))
    (if (= mode 3)
      (setq pt data)
      (if (or (= mode 5) (= mode 25))
        (progn
          (ej:preview_clear)
          (ej:preview_add
            (list (cons 0 "LINE") (cons 100 "AcDbEntity") (cons 100 "AcDbLine")
                  (cons 10 pt1) (cons 11 data)))
          (setq dx (- (car data) (car pt1)))
          (ej:preview_text pt1 data 0.0 dx jewon_display tht sub_pipe)
        )
        (if (= mode 2)
          (cond
            ((= data 13) (setq pt pt1))
            ((= data 32) (setq pt pt1))
            ((or (= data 27) (= data 3))
              (ej:preview_clear)
              (setq pt 'cancel)
            )
          )
        )
      )
    )
  )
  (ej:preview_clear)
  (if (= pt 'cancel) nil pt)
)
;; grread 텍스트 방향 선택 및 제원 문자열 미리보기
(defun ej:rubber_text_angle (prompt pt1 pt2 dx jewon_display tht sub_pipe / data mode ang cur_ang)
  (princ prompt)
  (setq cur_ang 0.0)
  (ej:preview_clear)
  (ej:preview_text pt1 pt2 cur_ang dx jewon_display tht sub_pipe)
  (while (not ang)
    (setq data (grread t 15 0)
          mode (car data)
          data (cadr data))
    (cond
      ((= mode 3)
        (setq cur_ang (rem (* (/ pi 2.0) (fix (+ 0.5 (/ (angle pt2 data) (/ pi 2.0))))) (* 2.0 pi))
              ang cur_ang))
      ((or (= mode 5) (= mode 25))
        (setq cur_ang (rem (* (/ pi 2.0) (fix (+ 0.5 (/ (angle pt2 data) (/ pi 2.0))))) (* 2.0 pi)))
        (ej:preview_clear)
        (ej:preview_text pt1 pt2 cur_ang dx jewon_display tht sub_pipe))
      ((= mode 2)
        (cond
          ((= data 13) (setq ang 0.0))
          ((= data 32) (setq ang 0.0))
          ((or (= data 27) (= data 3)) (ej:preview_clear) (setq ang 'cancel))
        )
      )
    )
  )
  (ej:preview_clear)
  (if (= ang 'cancel) nil ang)
)

;; grread 방향 선택 미리보기
(defun ej:rubber_angle (prompt base_pt grid_rows pt1 pt2 dx jewon_display tht sub_pipe leader_ang / data mode ang cur_ang)
  (princ prompt)
  (setq cur_ang 0.0)
  (ej:preview_section base_pt grid_rows cur_ang pt1 pt2 leader_ang dx jewon_display tht sub_pipe)
  (while (not ang)
    (setq data (grread t 15 0)
          mode (car data)
          data (cadr data))
    (cond
      ((= mode 3)
        (setq cur_ang (rem (* (/ pi 2.0) (fix (+ 0.5 (/ (angle base_pt data) (/ pi 2.0))))) (* 2.0 pi))
              ang cur_ang))
      ((or (= mode 5) (= mode 25))
        (setq cur_ang (rem (* (/ pi 2.0) (fix (+ 0.5 (/ (angle base_pt data) (/ pi 2.0))))) (* 2.0 pi)))
        (ej:preview_section base_pt grid_rows cur_ang pt1 pt2 leader_ang dx jewon_display tht sub_pipe))
      ((= mode 2)
        (cond
          ((= data 13) (setq ang 0.0))
          ((= data 32) (setq ang 0.0))
          ((or (= data 27) (= data 3)) (ej:preview_clear) (setq ang 'cancel))
        )
      )
    )
  )
  (ej:preview_clear)
  (if (= ang 'cancel) nil ang)
)

;; --- 단면(사각테두리 + 원 + 선택된 관 해치) 작도 함수 ---
;; 가로 칸 크기(slot_size)는 전체 최대 관경 기준, 각 단의 높이는 해당 단의 최대 관경 기준, sec_ang으로 회전
(defun ej:draw_section (base_pt grid_rows sec_ang / bx by max_dia max_r max_c r c cell dia is_h slot_size
                                                   row_heights row_max draw_w draw_h cur_y row_h p1 p2 p3 p4 cx cy cpt rad)
  (setq bx (car base_pt) by (cadr base_pt))
  (setq max_dia 0 max_r 0 max_c 0 r 0)
  (foreach row grid_rows
    (setq c 0)
    (foreach cell row
      (setq dia (car cell))
      (if (> dia 0)
        (progn
          (if (> dia max_dia) (setq max_dia dia))
          (if (> r max_r) (setq max_r r))
          (if (> c max_c) (setq max_c c))
        )
      )
      (setq c (1+ c))
    )
    (setq r (1+ r))
  )

  (setq slot_size (/ max_dia 100.0))

  ;; 각 단(0 ~ max_r)의 실제 폭(관들은 밀착, 빈 칸은 slot_size)과 높이 계산
  (setq row_heights nil draw_w 0.0 draw_h 0.0 r 0)
  (while (<= r max_r)
    (setq row_max 0 row_last_c -1 c 0)
    (foreach cell (nth r grid_rows)
      (if (/= (car cell) 0)
        (progn
          (setq row_last_c c)
          (if (> (car cell) row_max) (setq row_max (car cell)))
        )
      )
      (setq c (1+ c))
    )
    (setq row_w 0.0 c 0)
    (while (<= c row_last_c)
      (setq dia (car (nth c (nth r grid_rows))))
      (setq row_w (+ row_w (cond ((> dia 0) (/ dia 100.0)) ((< dia 0) (abs dia)) (t slot_size))))
      (setq c (1+ c))
    )
    (if (> row_w draw_w) (setq draw_w row_w))
    (setq row_h (if (> row_max 0) (/ row_max 100.0) slot_size))
    (setq row_heights (append row_heights (list row_h)))
    (setq draw_h (+ draw_h row_h))
    (setq r (1+ r))
  )

  (setq p1 (ej:rot_pt (list bx by) base_pt sec_ang)
        p2 (ej:rot_pt (list (+ bx draw_w) by) base_pt sec_ang)
        p3 (ej:rot_pt (list (+ bx draw_w) (+ by draw_h)) base_pt sec_ang)
        p4 (ej:rot_pt (list bx (+ by draw_h)) base_pt sec_ang))

  ;; 외곽 사각 테두리
  (entmake (list (cons 0 "LWPOLYLINE") (cons 8 "SC983") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline")
                 (cons 90 4) (cons 70 1)
                 (cons 10 p1) (cons 10 p2) (cons 10 p3) (cons 10 p4)))

  ;; 사용자가 선택한 (행, 열) 위치에 원 및 해치 작도 (관들은 서로 밀착)
  (setq cur_y by r 0)
  (while (<= r max_r)
    (setq row_h (nth r row_heights))
    (setq cx bx)
    (foreach cell (nth r grid_rows)
      (setq dia (car cell) is_h (cdr cell))
      (cond
        ((> dia 0)
          (setq rad (/ (/ dia 100.0) 2.0))
          (setq cpt (ej:rot_pt (list (+ cx rad) (+ cur_y (/ row_h 2.0))) base_pt sec_ang))
          (entmake (list (cons 0 "CIRCLE")
                         (cons 8 "SC983")
                         (cons 10 (list (car cpt) (cadr cpt) 0.0))
                         (cons 40 rad)))
          (if is_h
            (entmake
              (list
                (cons 0 "HATCH")
                (cons 8 "SC983")
                (cons 100 "AcDbEntity")
                (cons 100 "AcDbHatch")
                (cons 10 (list 0.0 0.0 0.0))
                (cons 210 (list 0.0 0.0 1.0))
                (cons 2 "SOLID")
                (cons 70 1)
                (cons 71 0)
                (cons 91 1)
                (cons 92 1)
                (cons 93 1)
                (cons 72 2)
                (cons 10 (list (car cpt) (cadr cpt) 0.0))
                (cons 40 rad)
                (cons 50 0.0)
                (cons 51 (* 2.0 pi))
                (cons 73 1)
                (cons 97 0)
                (cons 75 0)
                (cons 76 1)
                (cons 98 1)
                (cons 10 (list (car cpt) (cadr cpt) 0.0))
              )
            )
          )
          (setq cx (+ cx (* rad 2.0)))
        )
        ((< dia 0) (setq cx (+ cx (abs dia))))
        (t (setq cx (+ cx slot_size)))
      )
    )
    (setq cur_y (+ cur_y row_h))
    (setq r (1+ r))
  )
  (list p1 p2 p3 p4)
)

;; --- EJJ: 연장값 표시 형식 일괄 변경 및 인출선 길이 보정 ---
(defun ej:replace_len_precision (str precision len_value / lpos dpos num_start num_len prefix suffix numstr old_numstr)
  (setq lpos (vl-string-search "/L" str)
        dpos (if lpos (vl-string-search "/D" str (+ lpos 2)) nil))
  (if lpos
    (progn
      (setq num_start (+ lpos 3)
            num_len (if dpos
                     (max 0 (- dpos lpos 2))
                     (max 0 (- (strlen str) lpos 2)))
            old_numstr (substr str num_start num_len)
            prefix (substr str 1 (+ lpos 2))
            suffix (if dpos (substr str (+ dpos 1)) "")
            len_value (cond
                        ((numberp len_value) len_value)
                        ((and len_value (= (type len_value) 'STR) (/= len_value ""))
                         (atof len_value))
                        (t (atof old_numstr)))
            numstr (ej:format_length len_value precision))
      (strcat prefix numstr suffix)
    )
    str
  )
)

(defun ej:ss_add_entities (ent ss /)
  (if (and ent (not (ssmemb ent ss))) (ssadd ent ss))
  ss
)

(defun ej:collect_text_entities (layer_name / ss_all ss_text ss_mtext ent)
  (setq ss_all (ssadd))
  (setq ss_text (ssget "X" (list (cons 8 layer_name) (cons 0 "TEXT"))))
  (if ss_text
    (progn
      (setq ent 0)
      (repeat (sslength ss_text)
        (ej:ss_add_entities (ssname ss_text ent) ss_all)
        (setq ent (1+ ent))
      )
    )
  )
  (setq ss_mtext (ssget "X" (list (cons 8 layer_name) (cons 0 "MTEXT"))))
  (if ss_mtext
    (progn
      (setq ent 0)
      (repeat (sslength ss_mtext)
        (ej:ss_add_entities (ssname ss_mtext ent) ss_all)
        (setq ent (1+ ent))
      )
    )
  )
  ss_all
)

(defun ej:text_width (str ent / data ht style result)
  (setq data (entget ent)
        ht (cdr (assoc 40 data)))
  (if (not ht) (setq ht (getvar "TEXTSIZE")))
  (setq style (cdr (assoc 7 data)))
  (if (not style) (setq style (getvar "TEXTSTYLE")))
  (setq result (textbox (list (cons 1 str) (cons 40 ht) (cons 7 style))))
  (abs (- (car (cadr result)) (car (car result))))
)

(defun ej:get_linked_polyline (text_ent / text_handle ss_all ent ent_data xdata appdata item handle)
  (setq text_handle (cdr (assoc 5 (entget text_ent)))
        ss_all nil)
  (foreach type '("POLYLINE" "LWPOLYLINE")
    (if (not handle)
      (progn
        (setq ss_all (ssget "X" (list (cons 0 type))))
        (if ss_all
          (progn
            (setq ent 0)
            (while (and (< ent (sslength ss_all)) (not handle))
              (setq ent_data (entget (ssname ss_all ent) '("EJ_LINK"))
                    xdata (cdr (assoc -3 ent_data)))
              (if xdata
                (foreach appdata xdata
                  (if (= (car appdata) "EJ_LINK")
                    (foreach item (cdr appdata)
                      (if (and (= (car item) 1005) (= (cdr item) text_handle))
                        (setq handle (ssname ss_all ent))
                      )
                    )
                  )
                )
              )
              (setq ent (1+ ent))
            )
          )
        )
      )
    )
  )
  handle
)

(defun ej:get_od_len (poly_ent / len_value)
  (setq len_value nil)
  (if (and poly_ent ade_odgetfield
           (member (strcase "EJ_DATA") (mapcar 'strcase (ade_odtablelist))))
    (setq len_value (ade_odgetfield poly_ent "EJ_DATA" "LEN" 0))
  )
  (cond
    ((numberp len_value) len_value)
    ((and len_value (= (type len_value) 'STR)) (atof len_value))
    (t nil)
  )
)

(defun ej:update_text_entities (text_ent text_layer precision / ss ent data old_text new_text first_ent old_width new_width
                                                                  poly_ent len_value)
  (setq ss (ej:collect_text_entities text_layer)
        ent 0)
  ;; 선택한 문자열의 실제 폭 변화량을 먼저 계산한다.
  (setq data (entget text_ent)
        old_text (cdr (assoc 1 data))
        poly_ent (ej:get_linked_polyline text_ent)
        len_value (ej:get_od_len poly_ent))
  (if (and old_text (vl-string-search "/L" old_text))
    (progn
      (setq new_text (ej:replace_len_precision old_text precision len_value)
            old_width (ej:text_width old_text text_ent)
            new_width (ej:text_width new_text text_ent))
    )
  )
  (if ss
    (repeat (sslength ss)
      (setq first_ent (ssname ss ent)
            data (entget first_ent)
            old_text (cdr (assoc 1 data)))
      (if (and old_text (vl-string-search "/L" old_text))
        (progn
          (setq poly_ent (ej:get_linked_polyline first_ent)
                len_value (ej:get_od_len poly_ent))
          (setq new_text (ej:replace_len_precision old_text precision len_value)
                data (subst (cons 1 new_text) (assoc 1 data) data))
          (if (and (= first_ent text_ent) (not old_width))
            (setq old_width (ej:text_width old_text first_ent)
                  new_width (ej:text_width new_text first_ent)))
          (entmod data)
          (entupd first_ent)
          (if (and poly_ent ade_odsetfield)
            (ade_odsetfield poly_ent "EJ_DATA" "SPEC" 0 new_text)
          )
        )
      )
      (setq ent (1+ ent))
    )
  )
  (if (and old_width new_width) (- new_width old_width) 0.0)
)

(defun ej:polyline_vertices (ent / data vert_list next_ent next_data)
  (setq data (entget ent)
        vert_list nil)
  (if (= (cdr (assoc 0 data)) "POLYLINE")
    (progn
      (setq next_ent (entnext ent))
      (while (and next_ent (= (cdr (assoc 0 (entget next_ent))) "VERTEX"))
        (setq next_data (entget next_ent))
        (setq vert_list (append vert_list (list (cdr (assoc 10 next_data)))))
        (setq next_ent (entnext next_ent))
      )
    )
    (foreach pair data
      (if (= (car pair) 10) (setq vert_list (append vert_list (list (cdr pair)))))
    )
  )
  vert_list
)

(defun ej:adjust_polyline_last_vertex (ent delta / data verts p1 p2 pt vec len unit new_pt new_pair
                                                        next_ent next_data last_vertex_ent)
  (if (and ent (> (abs delta) 1e-6))
    (progn
      (setq data (entget ent)
            verts (ej:polyline_vertices ent))
      (if (>= (length verts) 2)
        (progn
          (setq p1 (nth (- (length verts) 2) verts)
                p2 (last verts)
                vec (mapcar '- p2 p1)
                len (sqrt (+ (* (car vec) (car vec)) (* (cadr vec) (cadr vec))))
                unit (if (> len 1e-6) (mapcar '(lambda (v) (/ v len)) vec) '(0.0 0.0))
                new_pt (list (+ (car p2) (* delta (car unit)))
                             (+ (cadr p2) (* delta (cadr unit)))
                             (if (>= (length p2) 3) (caddr p2) 0.0)))
          (if (= (cdr (assoc 0 data)) "POLYLINE")
            (progn
              (setq next_ent (entnext ent)
                    next_data nil
                    last_vertex_ent nil)
              (while (and next_ent (= (cdr (assoc 0 (entget next_ent))) "VERTEX"))
                (setq next_data (entget next_ent))
                (setq last_vertex_ent next_ent)
                (setq next_ent (entnext next_ent))
              )
              (if last_vertex_ent
                (progn
                  (setq next_data (subst (cons 10 new_pt) (assoc 10 next_data) next_data))
                  (entmod next_data)
                  (entupd last_vertex_ent)
                )
              )
            )
            (progn
              (setq new_pair nil)
              (foreach pair data
                (if (= (car pair) 10) (setq new_pair pair))
              )
              (if new_pair
                (progn
                  (setq data (subst (cons 10 new_pt) new_pair data))
                  (entmod data)
                  (entupd ent)
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun ej:adjust_leader_entities (layer_name delta / ss ent type ss_type data p1 p2 vec len unit)
  (if (and layer_name (> (abs delta) 1e-6))
    (foreach type '("POLYLINE" "LWPOLYLINE" "LINE")
      (setq ss_type (ssget "X" (list (cons 8 layer_name) (cons 0 type))))
      (if ss_type
        (progn
          (setq ent 0)
          (repeat (sslength ss_type)
            (setq ss (ssname ss_type ent))
            (if (= type "LINE")
              (progn
                (setq data (entget ss)
                      p1 (cdr (assoc 10 data))
                      p2 (cdr (assoc 11 data))
                      vec (mapcar '- p2 p1)
                      len (sqrt (+ (* (car vec) (car vec)) (* (cadr vec) (cadr vec))))
                      unit (if (> len 1e-6) (mapcar '(lambda (v) (/ v len)) vec) '(0.0 0.0))
                      p2 (list (+ (car p2) (* delta (car unit)))
                               (+ (cadr p2) (* delta (cadr unit)))
                               (if (>= (length p2) 3) (caddr p2) 0.0)))
                (setq data (subst (cons 11 p2) (assoc 11 data) data))
                (entmod data)
                (entupd ss)
              )
              (ej:adjust_polyline_last_vertex ss delta)
            )
            (setq ent (1+ ent))
          )
        )
      )
    )
  )
)

(defun ej:adjust_selected_leader (ent delta / data type p1 p2 vec len unit last_ent last_data verts)
  (if (and ent (> (abs delta) 1e-6))
    (progn
      (setq data (entget ent)
            type (cdr (assoc 0 data)))
      (cond
        ((= type "LINE")
          (setq p1 (cdr (assoc 10 data))
                p2 (cdr (assoc 11 data))
                vec (mapcar '- p2 p1)
                len (sqrt (+ (* (car vec) (car vec)) (* (cadr vec) (cadr vec))))
                unit (if (> len 1e-6) (mapcar '(lambda (v) (/ v len)) vec) '(0.0 0.0))
                p2 (list (+ (car p2) (* delta (car unit)))
                         (+ (cadr p2) (* delta (cadr unit)))
                         (if (>= (length p2) 3) (caddr p2) 0.0)))
          (setq data (subst (cons 11 p2) (assoc 11 data) data))
          (entmod data)
          (entupd ent)
        )
        ((= type "LWPOLYLINE")
          (setq verts nil)
          (foreach pair data
            (if (= (car pair) 10) (setq verts (append verts (list (cdr pair)))))
          )
          (if (>= (length verts) 2)
            (progn
              (setq p1 (nth (- (length verts) 2) verts)
                    p2 (last verts)
                    vec (mapcar '- p2 p1)
                    len (sqrt (+ (* (car vec) (car vec)) (* (cadr vec) (cadr vec))))
                    unit (if (> len 1e-6) (mapcar '(lambda (v) (/ v len)) vec) '(0.0 0.0))
                    p2 (list (+ (car p2) (* delta (car unit)))
                             (+ (cadr p2) (* delta (cadr unit)))
                             (if (>= (length p2) 3) (caddr p2) 0.0)))
              (setq last_data nil)
              (foreach pair data
                (if (= (car pair) 10)
                  (setq last_data pair)
                )
              )
              (if last_data
                (progn
                  (setq data (subst (cons 10 p2) last_data data))
                  (entmod data)
                  (entupd ent)
                )
              )
            )
          )
        )
        ((= type "POLYLINE")
          (ej:adjust_polyline_last_vertex ent delta)
        )
      )
    )
  )
)

(defun c:EJJ (/ text_sel text_ent text_layer precision delta)
  (setq text_sel (entsel "\n연장값 문자열을 선택하세요: "))
  (if (not text_sel)
    (princ "\n문자열을 선택하지 않았습니다.")
    (progn
      (setq text_ent (car text_sel)
            text_layer (cdr (assoc 8 (entget text_ent))))
      (if (not (member (cdr (assoc 0 (entget text_ent))) '("TEXT" "MTEXT")))
        (princ "\nTEXT 또는 MTEXT 문자열을 선택해야 합니다.")
        (progn
          (setq precision
            (getint "\n연장 표시 형식 [0:정수/1:소수점1자리] <1>: ")
          )
          (if (null precision) (setq precision 1))
          (if (not (member precision '(0 1))) (setq precision 1))
          (setq delta (ej:update_text_entities text_ent text_layer precision))
          (princ (strcat "\n[EJJ] "
                         (if (= precision 1) "연장값 소수점 1자리로" "연장값 정수로")
                         " 일괄 변경 완료."))
        )
      )
    )
  )
  (princ)
)

;; --- 메인 명령어: EJ ---
(defun ej:show_ej_dialog (dclpath / dlg_result calc_depth)
  (setq dlg_result nil)
  (ej:set_setting "simdo" "")
  (while (not (member dlg_result '(0 1)))
    (setq *ej:dcl_id* (load_dialog dclpath))
    (if (not (new_dialog "ej_dlg" *ej:dcl_id*))
      (setq dlg_result 0)
      (progn
        (set_tile "sulchi" (ej:get_setting "sulchi"))
        (set_tile "simdo" (ej:get_setting "simdo"))
        (set_tile "txt_ht" (ej:get_setting "txt_ht"))
        (set_tile "txt_st" (ej:get_setting "txt_st"))

        (start_list "mat_list")
        (mapcar 'add_list '("ELP" "PE" "SP" "HP" "PVC"))
        (end_list)
        (set_tile "mat_list" (ej:get_setting "mat_idx"))
        (ej:update_grid_ui)

        (foreach rr '(0 1 2)
          (foreach cc '(0 1 2 3 4 5 6 7 8 9)
            (action_tile (strcat "g_" (itoa rr) "_" (itoa cc))
                         (strcat "(ej:edit_cell " (itoa rr) " " (itoa cc) ")"))
          )
        )
        (action_tile "mat_list" "(ej:update_grid_ui)")
        (action_tile "btn_clear" "(setq *ej:grid* (ej:make_empty_grid))(ej:update_grid_ui)")
        (action_tile "calc_depth"
          "(ej:set_setting \"sulchi\" (get_tile \"sulchi\"))(ej:set_setting \"mat_idx\" (get_tile \"mat_list\"))(ej:set_setting \"simdo\" (get_tile \"simdo\"))(ej:set_setting \"txt_ht\" (get_tile \"txt_ht\"))(ej:set_setting \"txt_st\" (get_tile \"txt_st\"))(done_dialog 2)")
        (action_tile "accept"
          "(setq sulchi_val (get_tile \"sulchi\") mat_idx (get_tile \"mat_list\") simdo_val (get_tile \"simdo\") txt_ht_val (get_tile \"txt_ht\") txt_st_val (get_tile \"txt_st\"))(done_dialog 1)")

        (setq dlg_result (start_dialog))
        (unload_dialog *ej:dcl_id*)

        (if (= dlg_result 2)
          (progn
            (setq calc_depth (ej:calculate_selected_depth))
            (if calc_depth
              (progn
                (ej:set_setting "simdo" calc_depth)
                (princ (strcat "\n[EJ] 평균 심도 계산값: " calc_depth))
              )
              (princ "\n[EJ] 선택된 텍스트 중 유효한 심도값이 없습니다.")
            )
            ;; 계산 후에는 원래 심도 입력란을 포함한 DCL을 즉시 다시 연다.
            (setq dlg_result nil)
          )
        )
      )
    )
  )
  dlg_result
)

(defun c:ej (/ old_layer old_osmode dclpath f dlg_result r c
               sulchi_val mat_idx mat_txt simdo_val txt_ht_val txt_st_val
               layout_res tot_w tot_h main_pipe sub_pipe non_empty_rows corr_str
               targetent selgan gangudist exist_id_qty
               pt1 pt2 pt3 ang dx tht temp_text_elist text_bounding_box text_width
               prefix_box prefix_width x_gap jullen x1 y1 txt_pt sub_txt_pt jewon_display
               leader_ent text_ent sec_pt xdata)

  (setq old_layer (getvar "clayer") old_osmode (getvar "osmode"))
  (if (null (ej:check_table))
    (progn (alert "Map Object Data 기능을 사용할 수 없습니다.") (exit))
  )

  (if (or (not *ej:grid*)
          (/= (length *ej:grid*) 3)
          (/= (length (car *ej:grid*)) 10)
          (not (listp (caar *ej:grid*))))
    (setq *ej:grid* (ej:make_empty_grid))
  )

  ;; 동적 DCL 생성 (메인 창 + 셀 입력 서브 창)
  (setq dclpath (strcat (getenv "TEMP") "\\ej_dlg.dcl"))
  (setq f (open dclpath "w"))
  (write-line "ej_cell_dlg : dialog { label = \"관경 / 공백 입력\";" f)
  (write-line " : radio_row {" f)
  (write-line "  : radio_button { label = \"관(원) mm\"; key = \"type_pipe\"; }" f)
  (write-line "  : radio_button { label = \"공백(간격) m\"; key = \"type_gap\"; }" f)
  (write-line " }" f)
  (write-line " : row {" f)
  (write-line "  : edit_box { label = \"값(mm 또는 m)\"; key = \"cell_val\"; edit_width = 10; allow_accept = true; }" f)
  (write-line "  : toggle { label = \"공수(채움/해치)\"; key = \"cell_hatch\"; }" f)
  (write-line " }" f)
  (write-line " : row {" f)
  (write-line "  : button { label = \"확인\"; key = \"accept\"; is_default = true; }" f)
  (write-line "  : button { label = \"비우기\"; key = \"btn_del\"; }" f)
  (write-line "  : button { label = \"취소\"; key = \"cancel\"; is_cancel = true; }" f)
  (write-line " }" f)
  (write-line "}" f)

  (write-line "ej_dlg : dialog { label = \"전기관로 제원 입력 및 단면 작도 (EJ)\";" f)
  (write-line " : row {" f)
  (write-line "  : edit_box { label = \"매설년도\"; key = \"sulchi\"; edit_width = 8; fixed_width = true; }" f)
  (write-line "  : popup_list { label = \"관종\"; key = \"mat_list\"; width = 8; fixed_width = true; }" f)
  (write-line "  : edit_box { label = \"심도(m)\"; key = \"simdo\"; edit_width = 7; fixed_width = true; }" f)
  (write-line "  : button { label = \"심도계산\"; key = \"calc_depth\"; width = 9; fixed_width = true; }" f)
  (write-line " }" f)
  (write-line " : boxed_column { label = \"관로 배열 (3단 x 10열 : 칸을 클릭하여 관경 및 공수 입력, * = 해치)\";" f)
  (foreach r '(2 1 0)
    (write-line (strcat "  : row { : text { label = \"" (nth r '("1단(하)" "2단(중)" "3단(상)")) "\"; width = 7; }") f)
    (setq c 0)
    (repeat 10
      (write-line (strcat "   : button { key = \"g_" (itoa r) "_" (itoa c) "\"; label = \".\"; width = 6; fixed_width = true; }") f)
      (setq c (1+ c))
    )
    (write-line "  }" f)
    (write-line (strcat "  : row { : text { label = \"\"; width = 7; } : text { key = \"vis_" (itoa r) "\"; width = 60; } }") f)
  )
  (write-line "  : row { : text { key = \"preview_txt\"; width = 55; } : button { label = \"전체초기화\"; key = \"btn_clear\"; width = 10; } }" f)
  (write-line "  : image { key = \"sec_preview\"; width = 62; height = 9; color = 0; }" f)
  (write-line " }" f)
  (write-line " : row { : edit_box { label = \"글자 높이\"; key = \"txt_ht\"; } : edit_box { label = \"텍스트 스타일\"; key = \"txt_st\"; edit_width = 15; } }" f)
  (write-line " : row { : button { label = \"확인\"; key = \"accept\"; is_default = true; } : button { label = \"취소\"; key = \"cancel\"; is_cancel = true; } }" f)
  (write-line "}" f)
  (close f)

  (setq dlg_result (ej:show_ej_dialog dclpath))

  (if (= dlg_result 1)
    (progn
      (setq simdo_val (ej:format_depth simdo_val))
      (ej:set_setting "sulchi" sulchi_val)
      (ej:set_setting "mat_idx" mat_idx)
      (ej:set_setting "simdo" simdo_val)
      (ej:set_setting "txt_ht" txt_ht_val)
      (ej:set_setting "txt_st" txt_st_val)

      (setq mat_txt (nth (atoi mat_idx) '("ELP" "PE" "SP" "HP" "PVC")))
      (setq layout_res (ej:calc_layout *ej:grid* mat_txt))
      (setq tot_w (car layout_res)
            tot_h (cadr layout_res)
            main_pipe (caddr layout_res)
            sub_pipe (cadddr layout_res)
            non_empty_rows (nth 4 layout_res))

      (if (= tot_w 0.0)
        (progn (alert "입력된 관로가 없습니다.") (exit))
      )

      (setq corr_str (strcat (rtos tot_w 2 2) "X" (rtos tot_h 2 2)))

      ;; 대상 선형 선택
      (setq targetent (entsel "\nEJ >> 대상 전기관로(Polyline)를 선택하세요: "))
      (if (not targetent) (progn (setvar "clayer" old_layer) (setvar "osmode" old_osmode) (exit)))
      (setq selgan (car targetent) gangudist (ej:pl_dist selgan))


      ;; 기존 OD 레코드 확인
      (setq exist_id_qty (if (member (strcase "EJ_DATA") (mapcar 'strcase (ade_odtablelist)))
                           (ade_odrecordqty selgan "EJ_DATA") 0))

      ;; 제원 문자열 조립 (심사용 기본값: L연장은 소수점 1자리)
      (setq jewon_display (strcat sulchi_val "/" mat_txt "/" main_pipe "/" corr_str "/L" (ej:format_length gangudist 1) "/D" simdo_val))

      (setq tht (atof txt_ht_val))
      (if (<= tht 0.0) (setq tht 1.0))
      (if (and txt_st_val (/= txt_st_val "")) (setvar "TEXTSTYLE" txt_st_val))

      ;; 출발점 확정 후 꺾임점 이동부터 제원 문자열도 함께 미리보기
      (setvar "osmode" 512) (setq pt1 (getpoint "\n지시선 시작점: "))
      (setvar "osmode" 0)   (setq pt2 (ej:rubber_leader_point "\n지시선 꺽임점: " pt1 jewon_display tht sub_pipe))
      (if (not pt2) (progn (setvar "clayer" old_layer) (setvar "osmode" old_osmode) (exit)))

      (setq dx (- (car pt2) (car pt1)) dy (- (cadr pt2) (cadr pt1)))
      (setq ang (ej:rubber_text_angle "\n텍스트 방향 클릭 (상/하/좌/우) <우측>: " pt1 pt2 dx jewon_display tht sub_pipe))
      (if (not ang) (progn (setvar "clayer" old_layer) (setvar "osmode" old_osmode) (exit)))
      (setq is_horz (or (equal ang 0.0 0.001) (equal ang pi 0.001) (equal ang (* pi 2.0) 0.001)))

      (setq temp_text_elist (list (cons 1 jewon_display) (cons 40 tht) (cons 7 (getvar "TEXTSTYLE"))))
      (setq text_bounding_box (textbox temp_text_elist))
      (setq text_width (abs (- (car (cadr text_bounding_box)) (car (car text_bounding_box)))))

      (setq x_gap (* tht 0.65))
      (if (and is_horz
               (or (and (>= dx 0) (< dy 0) (equal ang pi 0.001))
                   (and (< dx 0) (< dy 0) (equal ang 0.0 0.001))))
        (progn
          (setq x_gap (+ (* tht 1.0) (/ (* tht 2.0 (abs dx)) (max 0.1 (abs dy)))))
          (setq max_gap (max (* text_width 1.5) (* tht 10.0)))
          (if (> x_gap max_gap) (setq x_gap max_gap))
        )
      )
      (if is_horz
        (setq jullen (+ x_gap text_width (* tht 0.5)))
        (setq jullen (+ text_width (* tht 0.5)))
      )
      (setq pt3 (polar pt2 ang jullen))
      (setq x1 (car pt2) y1 (cadr pt2))

      (cond
        (is_horz
          (setq text_rot 0.0)
          (if (equal ang 0.0 0.001)
            (setq txt_pt (list (+ x1 x_gap) (+ y1 (* tht 0.65))))
            (setq txt_pt (list (- x1 x_gap text_width) (+ y1 (* tht 0.65))))
          )
        )
        (t
          (if (>= dx 0)
            (setq text_rot (* pi 1.5) txt_pt (list (+ x1 (* tht 0.65)) (max y1 (cadr pt3))))
            (setq text_rot (* pi 0.5) txt_pt (list (- x1 (* tht 0.65)) (min y1 (cadr pt3))))
          )
        )
      )

      (command "layer" "m" "SC982" "")
      (command "pline" pt1 pt2 pt3 "") (setq leader_ent (entlast))

      (command "layer" "m" "SC992" "")
      (if (= 0 (cdr (assoc 40 (tblsearch "STYLE" (getvar "TEXTSTYLE")))))
        (command "text" txt_pt tht (/ (* text_rot 180.0) pi) jewon_display)
        (command "text" txt_pt (/ (* text_rot 180.0) pi) jewon_display)
      )
      (setq text_ent (entlast))

      ;; 보조 관경 텍스트가 있으면 메인 텍스트의 관경 바로 위에 추가 (왼쪽으로 반칸 이동 반영)
      (if (/= sub_pipe "")
        (progn
          (setq prefix_box (textbox (list (cons 1 (strcat sulchi_val "/" mat_txt "/")) (cons 40 tht) (cons 7 (getvar "TEXTSTYLE")))))
          (setq prefix_width (abs (- (car (cadr prefix_box)) (car (car prefix_box)))))
          (setq sub_txt_pt (polar (polar txt_pt text_rot (+ prefix_width (* tht 0.25))) (+ text_rot (/ pi 2.0)) (* tht 1.5)))
          (if (= 0 (cdr (assoc 40 (tblsearch "STYLE" (getvar "TEXTSTYLE")))))
            (command "text" sub_txt_pt tht (/ (* text_rot 180.0) pi) sub_pipe)
            (command "text" sub_txt_pt (/ (* text_rot 180.0) pi) sub_pipe)
          )
        )
      )

      ;; 단면(사각테두리 + 원 + 해치) 위치 및 방향 사용자 지정 후 가장 가까운 꼭지점으로 인출선 연결
      (setq sec_pt (ej:rubber_point "\n단면(사각테두리/원) 기준점을 선택하세요: " pt1 *ej:grid* 0.0 pt1 pt2 ang dx jewon_display tht sub_pipe))
      (if sec_pt
        (progn
          (setq sec_ang (ej:rubber_angle "\n단면 방향 클릭 (상/하/좌/우) <우측>: " sec_pt *ej:grid* pt1 pt2 dx jewon_display tht sub_pipe ang))
          (if (not sec_ang) (setq sec_ang 0.0))
          (setq sec_corners (ej:draw_section sec_pt *ej:grid* sec_ang))
          (setq near_pt (car sec_corners))
          (foreach cp (cdr sec_corners)
            (if (< (distance pt1 cp) (distance pt1 near_pt))
              (setq near_pt cp)
            )
          )
          (command "layer" "m" "SC983" "")
          (command "pline" pt1 near_pt "")
        )
      )

      ;; Object Data 저장
      (if (null (member (strcase "EJ_DATA") (mapcar 'strcase (ade_odtablelist)))) (ej:check_table))
      (if (= exist_id_qty 0) (ade_odaddrecord selgan "EJ_DATA"))
      (ade_odsetfield selgan "EJ_DATA" "YEAR"   0 sulchi_val)
      (ade_odsetfield selgan "EJ_DATA" "MAT"    0 mat_txt)
      (ade_odsetfield selgan "EJ_DATA" "PIPE"   0 (if (/= sub_pipe "") (strcat main_pipe " " sub_pipe) main_pipe))
      (ade_odsetfield selgan "EJ_DATA" "CORR"   0 corr_str)
      (ade_odsetfield selgan "EJ_DATA" "DEPTH"  0 simdo_val)
      (ade_odsetfield selgan "EJ_DATA" "LEN"    0 gangudist)
      (ade_odsetfield selgan "EJ_DATA" "SPEC"   0 jewon_display)

      ;; XData 연결
      (setq xdata (list (list -3 (list "EJ_LINK" (cons 1005 (cdr (assoc 5 (entget text_ent))))))))
      (entmod (append (entget selgan) xdata))

      (setvar "clayer" old_layer) (setvar "osmode" old_osmode)
      (princ "\n[EJ] 전기관로 입력 및 단면 작도 완료.")
    )
  )
  (princ)
)

(princ "\nEJ_KR (전기관로 제원 입력 및 단면 작도) 로드됨. 실행: EJ=입력, EJJ=연장값 표시 형식 일괄 변경")
(princ)
