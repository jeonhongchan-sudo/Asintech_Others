(vl-load-com)

;;; ==========================================================================
;;; [LCH] Layer Distance & Alignment Checker
;;; 환경: AutoCAD Map 3D 2000 이상
;;; ==========================================================================

(defun lch:get-selected-layers (prompt_msg / ss i lay_list lay)
  (princ prompt_msg)
  (setq ss (ssget))
  (if (null ss) (exit))
  (setq lay_list '() i 0)
  (repeat (sslength ss)
    (setq lay (cdr (assoc 8 (entget (ssname ss i)))))
    (if (not (member lay lay_list)) (setq lay_list (cons lay lay_list)))
    (setq i (1+ i))
  )
  lay_list
)

;;; --- 명령어 1: LCH1 (라인 이탈 포인트 검수 및 삭제) ---
(defun c:LCH1 (/ base_lays base_str target_lays target_str off_limit ss_base ss_target
                 i t_en t_obj t_pt min_dist b_en b_obj temp_pt temp_dist err_count)
  (princ "\n[LCH1] 라인 이탈 포인트 검수 및 삭제를 시작합니다.")
  
  ;; 1. 기준 배관 레이어 선택 (다중 지원)
  (setq base_lays (lch:get-selected-layers "\n1. 기준(Base) 배관 레이어의 객체들을 선택하세요 (Enter로 종료): "))
  (princ (strcat "\n선택된 기준 배관 레이어: " (vl-princ-to-string base_lays)))

  ;; 2. 검수 대상 레이어 선택 (다중 레이어 지원)
  (setq target_lays (lch:get-selected-layers "\n2. 검수할 포인트/텍스트 레이어의 객체들을 선택하세요 (Enter로 종료): "))
  (princ (strcat "\n선택된 검수 대상 레이어: " (vl-princ-to-string target_lays)))

  ;; 3. 이탈 허용 범위 입력
  (setq off_limit (getdist "\n3. 이탈 허용 범위 (m) [다른 배관 무시용] <0.2>: "))
  (if (null off_limit) (setq off_limit 0.2))

  ;; 4. 객체 필터링
  (princ "\n검수 중... 잠시만 기다려 주십시오.")
  
  (setq base_str "")
  (foreach lay base_lays (setq base_str (strcat base_str lay ",")))
  (setq base_str (substr base_str 1 (1- (strlen base_str))))
  (setq ss_base (ssget "_X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 base_str) (cons 410 (getvar "CTAB")))))
  
  (setq target_str "")
  (foreach lay target_lays (setq target_str (strcat target_str lay ",")))
  (setq target_str (substr target_str 1 (1- (strlen target_str))))
  (setq ss_target (ssget "_X" (list '(0 . "POINT,TEXT,MTEXT") (cons 8 target_str) (cons 410 (getvar "CTAB")))))

  (if (and ss_base ss_target)
    (progn
      (if (not (tblsearch "LAYER" "_검수_이탈")) (command "layer" "m" "_검수_이탈" "c" "1" "" ""))
      (setq i 0 err_count 0)
      
      (repeat (sslength ss_target)
        (setq t_en (ssname ss_target i))
        (setq t_obj (vlax-ename->vla-object t_en))
        
        (if (member (vla-get-layer t_obj) target_lays) ; 선택된 레이어의 객체만 검수
          (progn
            (setq t_pt (vlax-get t_obj (if (= (vla-get-ObjectName t_obj) "AcDbPoint") 'Coordinates 'InsertionPoint)))
            (setq min_dist 1e9)
            
            (setq j 0)
            (repeat (sslength ss_base)
              (setq b_en (ssname ss_base j))
              (setq b_obj (vlax-ename->vla-object b_en))
              (if (not (vl-catch-all-error-p (setq temp_pt (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list b_obj t_pt)))))
                (progn
                  (setq temp_dist (distance t_pt temp_pt))
                  (if (< temp_dist min_dist) (setq min_dist temp_dist))
                )
              )
              (setq j (1+ j))
            )

            ;; 이탈 검수 로직: 허용오차 0.001보다 크고, 이탈 허용 범위(off_limit) 이내일 때 오류로 판단
            (if (and (> min_dist 0.001) (<= min_dist off_limit))
              (progn
                (entmake (list '(0 . "CIRCLE") '(8 . "_검수_이탈") (cons 10 t_pt) '(40 . 1.0) '(62 . 1))) ; 빨간색 원 (반지름 1.0)
                (setq err_count (1+ err_count))
              )
            )
          )
        )
        (setq i (1+ i))
      )
      (princ (strcat "\n[검수 완료] 총 " (itoa err_count) "개의 이탈 포인트를 마킹하였습니다."))
      (if (> err_count 0) (princ "\n'_검수_이탈' 레이어의 빨간색 원을 확인하세요."))
    )
    (princ "\n[오류] 선택한 레이어에 검수할 객체가 없습니다.")
  )
  (princ)
)

;;; --- 명령어 2: LCH2 (라인 위 포인트 간격 검수) ---
(defun c:LCH2 (/ base_lays base_str target_lays target_str dist_limit ss_base ss_target
                 i t_en t_obj t_pt min_dist target_line closest_on_line dist_along
                 line_data_list err_count b_en b_obj j p1 p2 gap mid_dist mid_pt)
  (princ "\n[LCH2] 라인 위 포인트 간격 검수를 시작합니다.")

  ;; 1. 기준 배관 레이어 선택 (다중 지원)
  (setq base_lays (lch:get-selected-layers "\n1. 기준(Base) 배관 레이어의 객체들을 선택하세요 (Enter로 종료): "))
  (princ (strcat "\n선택된 기준 배관 레이어: " (vl-princ-to-string base_lays)))

  ;; 2. 검수 대상 레이어 선택 (다중 레이어 지원)
  (setq target_lays (lch:get-selected-layers "\n2. 검수할 포인트/텍스트 레이어의 객체들을 선택하세요 (Enter로 종료): "))
  (princ (strcat "\n선택된 검수 대상 레이어: " (vl-princ-to-string target_lays)))

  ;; 3. 검수 기준 거리 입력
  (setq dist_limit (getdist "\n3. 검수 포인트 간 기준 거리 (m) <20.0>: "))
  (if (null dist_limit) (setq dist_limit 20.0))

  ;; 4. 객체 필터링
  (princ "\n검수 중... 잠시만 기다려 주십시오.")
  
  (setq base_str "")
  (foreach lay base_lays (setq base_str (strcat base_str lay ",")))
  (setq base_str (substr base_str 1 (1- (strlen base_str))))
  (setq ss_base (ssget "_X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 base_str) (cons 410 (getvar "CTAB")))))
  
  (setq target_str "")
  (foreach lay target_lays (setq target_str (strcat target_str lay ",")))
  (setq target_str (substr target_str 1 (1- (strlen target_str))))
  (setq ss_target (ssget "_X" (list '(0 . "POINT,TEXT,MTEXT") (cons 8 target_str) (cons 410 (getvar "CTAB")))))

  (if (and ss_base ss_target)
    (progn
      (if (not (tblsearch "LAYER" "_검수_간격")) (command "layer" "m" "_검수_간격" "c" "2" "" ""))
      
      ;; 라인별 데이터 리스트 초기화: ((line_ename . ( (dist_along_line . pt) ... )) ... )
      (setq line_data_list '())
      (setq i 0)
      (repeat (sslength ss_base)
        (setq line_data_list (cons (cons (ssname ss_base i) '()) line_data_list))
        (setq i (1+ i))
      )

      ;; 포인트들을 각 라인 시스템에 할당 (정확히 라인 위에 있는 점만 대상)
      (setq i 0)
      (repeat (sslength ss_target)
        (setq t_en (ssname ss_target i))
        (setq t_obj (vlax-ename->vla-object t_en))
        
        (if (member (vla-get-layer t_obj) target_lays) ; 선택된 레이어의 객체만 검수
          (progn
            (setq t_pt (vlax-get t_obj (if (= (vla-get-ObjectName t_obj) "AcDbPoint") 'Coordinates 'InsertionPoint)))
            (setq min_dist 1e9 target_line nil closest_on_line nil)
            
            (foreach item line_data_list
              (setq b_en (car item))
              (setq b_obj (vlax-ename->vla-object b_en))
              (if (not (vl-catch-all-error-p (setq temp_pt (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list b_obj t_pt)))))
                (progn
                  (setq temp_dist (distance t_pt temp_pt))
                  (if (< temp_dist min_dist)
                    (setq min_dist temp_dist target_line b_en closest_on_line temp_pt)
                  )
                )
              )
            )

            ;; 정확히 라인 위에 있는 경우만 간격 검수 대상에 포함 (허용오차 0.001)
            (if (<= min_dist 0.001)
              (progn
                (setq dist_along (vlax-curve-getDistAtPoint (vlax-ename->vla-object target_line) closest_on_line))
                (setq line_entry (assoc target_line line_data_list))
                (setq new_pts (cons (cons dist_along t_pt) (cdr line_entry)))
                (setq line_data_list (subst (cons target_line new_pts) line_entry line_data_list))
              )
            )
          )
        )
        (setq i (1+ i))
      )

      ;; 실제 거리 검수 루프
      (setq err_count 0)
      (foreach item line_data_list
        (setq b_en (car item))
        (setq pts_on_line (cdr item))
        
        (if (> (length pts_on_line) 1)
          (progn
            ;; 거리(dist_along) 기준으로 정렬 (인접 포인트 순서)
            (setq sorted_pts (vl-sort pts_on_line '(lambda (a b) (< (car a) (car b)))))
            
            (setq j 0)
            (repeat (1- (length sorted_pts))
              (setq p1 (nth j sorted_pts))
              (setq p2 (nth (1+ j) sorted_pts))
              (setq gap (abs (- (car p1) (car p2))))
              
              ;; 지정된 거리보다 떨어져 있으면
              (if (> gap dist_limit)
                (progn
                  ;; 해당 라인의 중간 지점 좌표 계산
                  (setq mid_dist (+ (car p1) (/ gap 2.0)))
                  (setq mid_pt (vlax-curve-getPointAtDist (vlax-ename->vla-object b_en) mid_dist))
                  ;; 써클 생성
                  (entmake (list '(0 . "CIRCLE") '(8 . "_검수_간격") (cons 10 mid_pt) '(40 . 1.0) '(62 . 2))) ; 노란색 원 (반지름 1.0)
                  (setq err_count (1+ err_count))
                )
              )
              (setq j (1+ j))
            )
          )
        )
      )
      (princ (strcat "\n[검수 완료] 간격 초과 지점 " (itoa err_count) "곳에 마킹하였습니다."))
      (if (> err_count 0) (princ "\n'_검수_간격' 레이어의 노란색 원을 확인하세요."))
    )
    (princ "\n[오류] 선택한 레이어에 검수할 객체가 없습니다.")
  )
  (princ)
)

(princ "\n명령어: LCH1 (이탈 포인트 검수), LCH2 (간격 검수)가 로드되었습니다.")
(princ)
