;; --- tool metadata ---
(setq *tool-commands* '("`lp" "`lp0"))

(vl-load-com)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;part 1
(defun c:rmenu ( / *error* cfg-file panel-scale theme col-grid col-hover col-back col-r1 col-r2 col-r3
                  cur-menu menu-db cmd-desc-db ring1 ring2 ring3 has-ring3 active-max-r
                  r-dead r-inner r-mid r-outer
                  gr center unit ents loop chosen-item cur-hover last-hover last-pt edit-target )

  (defun *error* (msg)
    (redraw)
    (if ents (foreach e ents (if (and e (entget e)) (entdel e))))
    (if (and msg (not (wcmatch (strcase msg) "*break*,*cancel*,*exit*")))
      (princ (strcat "\nerror: " msg))
    )
    (princ)
  )

  ;; -------------------------------------------------------------------------
  ;; 1. theme & scale settings (tuned for 27" 4k @ 150% dpi)
  ;; -------------------------------------------------------------------------
  (setq panel-scale 0.9)
  (if (= (getvar "colortheme") 1)
    (setq col-grid 252 col-hover 5 col-back 6 col-r1 1 col-r2 7 col-r3 94) ;; light theme
    (setq col-grid 8   col-hover 4 col-back 6 col-r1 2 col-r2 7 col-r3 3)  ;; dark theme
  )

  ;; -------------------------------------------------------------------------
  ;; 2. command descriptions & menu registry
  ;; item format: ("label" "description" "command1" ...)
  ;; -------------------------------------------------------------------------
  (setq cfg-file (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp"))

  (setq cmd-desc-db '(
    ("`aw" . "attribute update/write")
	
    ("`bx" . "block: explode all") ("`bn" . "block: new") ("`b0" . "block: layer 0 all props.")
	
    ("tk" . "dwg library/browser")
	
    ("jump2next" . "jump to next") ("jump2prev" . "jump to prev") ("jmg" . "jump file manage") ("jump2first" . "jump to first")
    ("jumpfolderfiles" . "choose file from jumpfoler") ("j2recentfile" . "jump to recent used files") ("js" . "change folder manually")
    ("jfd" . "jumpfolder delete") ("`jfr" . "jumpfolder recent") ("`jb" . "jump back") ("`jfav" . "jump favorites") ("g2f" . "go to file folder")
	
    ("`l00" . "layer: select and act (* support) ") ("`lf" . "layer: freeze") ("`ll" . "layer: lock") ("`lo" . "layer: off")
    ("`lwf" . "layer: (*) freeze") ("`lwl" . "layer: (*) lock") ("`lwo" . "layer: (*) off") ("`lvf" . "layer: vp freeze")
    ("`lcol" . "layer: color") ("`lr" . "layer: restore") ("`lprv" . "layer: preview") ("`l2" . "layer: switch to")("`lm" . "layer: merge")
	
    ("`mv" . "move in direction") ("m45" . "move at 45 deg")
	
    ("`pln" . "polyline: new") ("`plc" . "polyline: continue") ("`pch" . "polyline: convexhull")
    ("`pl1" . "polygon: 1") ("`pl2" . "polygon: 2")
	
    ("`p" . "plot: quick") ("`p0" . "plot: dialog")
	
    ("`rgbm" . "xref rgb change mode") ("`rgbx" . "xref rgb change") ("`rgbc" . "host rgb change") ("`c2l" . "color to layer")
	
    ("sv0" . "sync area in layouts") ("sv1" . "sync area in drawings") ("svs" . "sync view stop")
	
    ("`x" . "xref: main dialog") ("`xr" . "xref: reload") ("`xu" . "xref: unload") ("`xd" . "xref: detach") ("`xo" . "xref: open")
    ("xaa" . "xref: attach") ("xxr" . "xref: reload all") ("xxu" . "xref: unload all") ("xi" . "xref: isolate") ("xro" . "xref: read only") ("xrl" . "xref: load last unloaded") 
	
	("xrr" . "xref reload") ("xuu" . "xref unload") ("xdd" . "xref detach") ("xoo" . "xref open")
	
	("oxa" . "open xref acad") ("oxp" . "open xref cdx-plant") ("oxs" . "open xref cdx-structure") ("oxe" . "open xref cdx-equipment")
	
	("`2x" . "open xref cdx-plant") ("`2s" . "open xref cdx-structure") ("`2e" . "open xref cdx-equipment") ("`22" . "open xref")
	
	("xl2a" . "open xref autocad") ("xl2p" . "open xref plant") ("xl2s" . "open xref structure") ("xl2e" . "open xref equipment") ("checkrx" . "check and open x")

	("nga" . "nozzle generic attached") ("ensysvis" . "enhanced sysvis") ("ioo" . "isogen out") ("ibb" . "isogen batch") ("lpp2" . "line view palette2") ("lpp2c" . "line view palette2 close")  
	
	("ad" . "calculator dialog") ("a1" . "+") ("a2" . "-") ("a3" . "*") ("a4" . "/") ("s1" . "mm->in") ("s2" . "in->mm") ("s3" . "kg->lb") ("s4" . "lb->kg")
	
	("`sc" . "check structure") ("`dim" . "check if dimension is changed") ("`dim2" . "check if dimension is changed2") ("`d0" . "real dist and copy") ("`dx" . "x dist & copy") ("`dy" . "y dist & copy") ("`dz" . "z dist & copy") 

	("q1" . "quick line") ("q2" . "quick circle") ("q3" . "quick rectangle") ("q4" . "quick polyline") ("qx" . "quick cross & lock") ("xl2" . "quick...") ("fbc" . "front-back clip") ("fbe" . "front-back clip end") ("ob2wo" . "object to wipeout") ("w1" . "object to wipeout") ("w2" . "bring to back") ("w3" . "bring to front") ("gnn" . "group new") ("gxx" . "group explode") ("gpu" . "group purge") ("gaa" . "add to group") ("ssm" . "select similar match") ("`os" . "offset & strech") ("revlayer" . "create reversion layer") ("revl" . "create reversion layer") ("nc" . "ncopy") ("pll" . "purge") ("pll+" . "purge+") ("`q" . "quit & close") ("`w" . "save & close") ("`t" . "super trim") ("z0" . "zero z coordinate")
	
	("`fz" . "find & replace")

	("ic0" . "iso: clean start...") ("hd2i" . "iso: hdclamp tag to imperial") ("tag0" . "iso: clean tag")
    ("bx" . "iso: explode/break/del/block again") ("isosketch" . "iso: open isosketch")
	
	("icp1" . "isoclean 1: pipe tag# ") ("icw" . "isoclean: weld tag") ("icp2" . "isoclean 2: pipe cut length table") ("icb" . "isoclean: bom merge & renumber")
  
	("00" . "unit: unitless") ("mm" . "unit: mm") ("in" . "unit: inch") ("ff" . "find") ("dynmode3" . "dynmode on") ("nm" . "snap minus") ("np" . "snap plus") ("nn" . "snap: end") ("nnn" . "snap: none") ("io1" . "orthor cursor") ("io0" . "iso cursor") ("xx" . "roate x axis 90") ("yy" . "roate y axis 90") ("z1" . "roate z axis 90") ("z2" . "roate x axis -90") ("xy" . "current view as xy") ("uu" . "previousucs") ("oo" . "ucs on object") ("www" . "world ucs") ("xyz" . "xyz") ("vsw" . "view sw") ("vse" . "view se") ("vnw" . "view nw") ("vne" . "view ne") ("vtt" . "view top") ("vff" . "view front") ("vbb" . "view back") ("vll" . "view left") ("vrr" . "view right") ("vvv" . "view 3d vivid") ("vhh" . "view hidden") ("v2d" . "view 2d wireframe") ("v3d" . "view 3d realistic") ("zt" . "zoom extend") ("zz2" . "zoom to titleblock") ("ws" . "view wide&single") ("vps" . "viewport scale") ("mtabs" . "list files tab") ("`vbs1" . "run vbs script")
 
	("tml" . "text adjust: mid-left") ("tmr" . "text adjust: mid-right") ("tmc" . "text adjust: mid-center") ("ttl" . "text adjust: top-left") ("ttr" . "text adjust: top-right") ("ttc" . "text adjust: top-right") ("tbc" . "text adjust: bottom-center") ("t2m" . "text to match") ("tre" . "text to red") ("t2x" . "text to ? color") 

    ("t1" . "text width: 1.0") ("t5" . "text width: 0.5") ("t6" . "text width: 0.6")
    ("t7" . "text width: 0.7") ("t8" . "text width: 0.8") ("t9" . "text width: 0.9")	
    ("tc1" . "text color 1") ("tc2" . "text color 2") ("tc3" . "text color 3") ("tc4" . "text color 4")
    ("tc5" . "text color 5") ("tc6" . "text color 6") ("tc7" . "text color 7") ("tc8" . "text color 8")
    ("tcb" . "text color bylayer") ("tcc" . "text color custom") ("`rq" . "input text with current date")
	
	("`th" . "text height")

  ))

  (defun get-cmd-desc (item / d-str c-str)
    (setq d-str (cadr item)
          c-str (caddr item))
    (cond
      ((wcmatch (strcase c-str) "@menu:*") (strcat "switch to " (substr c-str 7) " dial"))
      ((and d-str (/= d-str "")) d-str)
      ((cdr (assoc c-str cmd-desc-db)))
      (t "custom command")
    )
  )

  (defun load-default-db ()
    (setq menu-db '(
      ;; === master hub ===
      ("main"
        (("[draw]" "open draw & block tools" "@menu:draw") ("[layer]" "open layer & color tools" "@menu:layer")
         ("[xref]" "open xref & smartopen tools" "@menu:xref") ("[text]" "open text & attribute tools" "@menu:text")
         ("[iso]" "open cadworx & isoclean tools" "@menu:iso") ("[check]" "open check, calc & find tools" "@menu:check")
         ("[file]" "open file jump, plot & sync" "@menu:file") ("[set]" "views & settings" "@menu:set"))
        (("`q" "" "`q") ("`w" "" "`w") ("`t" "" "`t") ("pl-new" "" "`pln")
         ("blk-x" "" "`bx") ("blk-new" "" "`bn") ("mv-dir" "" "`mv") ("lay-frz" "" "`lf")
         ("lay-off" "" "`lo") ("lay-00" "" "`l00") ("x-main" "" "`x") ("x-rel" "" "`xr")
         ("dist-0" "" "`d0") ("find" "" "`fz") ("att-upd" "" "`aw") ("plot" "" "`p"))
        (("q1" "" "q1") ("q2" "" "q2") ("q3" "" "q3") ("q4" "" "q4")
         ("qx" "" "qx") ("pl-cont" "" "`plc") ("blk-0" "" "`b0") ("lay-lock" "" "`ll")
         ("lay-rst" "" "`lr") ("lay-prv" "" "`lprv") ("xr-unl" "" "`xu") ("xr-opn" "" "`xo")
         ("dist-x" "" "`dx") ("dist-y" "" "`dy") ("dist-z" "" "`dz") ("str." "" "`sc")
         ("next-dwg" "" "jump2next") ("prev-dwg" "" "jump2prev") ("sync-0" "" "sv0") ("sync-1" "" "sv1")
         ("00" "" "00") ("z0" "" "z0") ("z1" "" "z1") ("z2" "" "z2"))
      )

      ;; === 1. draw, pline, block & move ===
      ("draw"
        (("[back]" "return to main dial" "@menu:main") ("`t" "" "`t") ("ob2wo" "" "ob2wo") ("xl2" "" "xl2")
         ("pl-new" "" "`pln") ("blk-x" "" "`bx") ("mv-dir" "" "`mv") ("z0" "" "z0"))
        (("q1" "" "q1") ("q2" "" "q2") ("q3" "" "q3") ("q4" "" "q4") ("qx" "" "qx") ("fbc" "" "fbc") ("fbe" "" "fbe")
          ("w1" "" "w1") ("w2" "" "w2") ("w3" "" "w3") ("gnn" "" "gnn") ("gxx" "" "gxx") ("gpu" "" "gpu") ("gaa" "" "gaa") ("nc" "" "nc") ("pll" "" "pll"))
        (("ssm" "" "ssm") ("offset+" "" "`os") ("rev-lay" "" "revlayer") ("revl" "" "revl")  ("pll+" "" "pll+")
         ("pl-cont" "" "`plc") ("pl-hull" "" "`pch") ("purge" "" "`pl1") ("poly-2" "" "`pl2")
         ("blk-new" "" "`bn") ("blk-0" "" "`b0") ("mv-45" "" "m45")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 2. layers & truecolor ===
      ("layer"
        (("[back]" "return to main dial" "@menu:main") ("lay-00" "" "`l00") ("lay-frz" "" "`lf") ("lay-off" "" "`lo")
         ("lay-lck" "" "`ll") ("lay-rst" "" "`lr") ("lay-prv" "" "`lprv") ("lay-mrg" "" "`lm"))
        (("`lwf" "" "`lwf") ("`lwl" "" "`lwl") ("`lwo" "" "`lwo") ("`lvf" "" "`lvf")
         ("lay-col" "" "`lcol") ("`l2" "" "`l2") ("rgb-m" "" "`rgbm") ("rgb-x" "" "`rgbx")
         ("rgb-c" "" "`rgbc") ("col2lay" "" "`c2l")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
        (("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;part2
      ;; === 3. xref & smartopen ===
      ("xref"
        (("[back]" "return to main dial" "@menu:main") ("xr-main" "" "`x") ("xr-rel" "" "`xr") ("xr-unl" "" "`xu")
         ("xr-det" "" "`xd") ("xr-opn" "" "`xo") ("xr-att" "" "xaa") ("chk-rx" "" "checkrx"))
        (("xxr" "" "xxr") ("xxu" "" "xxu") ("xi" "" "xi") ("xro" "" "xro") ("xrl" "" "xrl") ("xrr" "" "xrr") ("xuu" "" "xuu") ("xdd" "" "xdd")
         ("xoo" "" "xoo") ("oxa" "" "oxa") ("oxp" "" "oxp") ("oxs" "" "oxs") ("oxe" "" "oxe") ("`2x" "" "`2x") ("`2s" "" "`2s") ("`2e" "" "`2e"))
        (("`22" "" "`22") ("xl2a" "" "xl2a") ("xl2p" "" "xl2p") ("xl2s" "" "xl2s") ("xl2e" "" "xl2e") ("rxrole" "" "rxrole")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 4. text & attributes ===
      ("text"
        (("[back]" "return to main dial" "@menu:main") ("att-upd" "" "`aw") ("txt-hgt" "" "`th") ("`rq" "" "`rq")
         ("tmc" "" "tmc") ("tbc" "" "tbc") ("txt2mtx" "" "t2m") ("txt2x" "" "t2x"))
        (("tml" "" "tml") ("tmr" "" "tmr") ("ttl" "" "ttl") ("ttr" "" "ttr") ("ttc" "" "ttc") ("tre" "" "tre")
         ("wid-1" "" "t1") ("wid-.5" "" "t5") ("wid-.6" "" "t6") ("wid-.7" "" "t7")
         ("wid-.8" "" "t8") ("wid-.9" "" "t9") ("col-1" "" "tc1") ("col-2" "" "tc2")
         ("col-3" "" "tc3") ("col-4" "" "tc4"))
        (("col-5" "" "tc5") ("col-6" "" "tc6") ("col-7" "" "tc7") ("col-8" "" "tc8")
         ("col-b" "" "tcb") ("col-c" "" "tcc")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 5. cadworx & iso clean ===
      ("iso"
        (("[back]" "return to main dial" "@menu:main") ("iso-cln" "" "ic0") ("tag-0" "" "tag0") ("exp-blk" "" "bx")
         ("iso-skt" "" "isosketch") ("nga" "" "nga") ("cdc" "" "cdc") ("clamp-i" "" "hd2i"))
        (("sysvis" "" "ensysvis") ("ioo" "" "ioo") ("ibb" "" "ibb") ("lpp2" "" "lpp2") ("lpp2c" "" "lpp2c")
         ("icp1" "" "icp1") ("icw" "" "icw") ("icp2" "" "icp2") ("icb" "" "icb")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
        (("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 6. checking, calculator & find ===
      ("check"
        (("[back]" "return to main dial" "@menu:main") ("dist-0" "" "`d0") ("dist-x" "" "`dx") ("dist-y" "" "`dy")
         ("dist-z" "" "`dz") ("str." "" "`sc") ("dim-1" "" "`dim") ("find" "" "`fz"))
        (("dim-2" "" "`dim2") ("calc" "" "ad") ("(+)" "" "a1") ("(-)" "" "a2")
         ("(*)" "" "a3") ("div (/)" "(/)" "a4") ("mm->in" "" "s1") ("in->mm" "" "s2")
         ("kg->lb" "" "s3") ("lb->kg" "" "s4")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
        (("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 7. files, jump, plot & sync ===
      ("file"
        (("[back]" "return to main dial" "@menu:main") ("`q" "" "`q") ("`w" "" "`w")("next-dwg" "" "jump2next") ("prev-dwg" "" "jump2prev") ("plot" "" "`p")
         ("plot-0" "" "`p0") ("dwg-lib" "" "tk") )
        (("jmg" "" "jmg") ("js" "" "js") ("jmp-fld" "" "`jfd") ("`jfr" "" "`jfr") ("`jb" "" "`jb") ("jmp-fav" "" "`jfav")
         ("1st-dwg" "" "jump2first") ("fld-list" "" "jumpfolderfiles") ("recent" "" "j2recentfile")
         ("go2file" "" "g2f") ("sync-s" "" "svs") ("sync-0" "" "sv0") ("sync-1" "" "sv1")
         ("." "" "") ("." "" "") ("." "" ""))
        (("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "")
         ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" "") ("." "" ""))
      )

      ;; === 8. settings, 3d views & menu config ===
      ("set"
        (("[back]" "return to main dial" "@menu:main") ("00" "" "00") 
		 ("mm" "" "mm") ("in" "" "in")
         ("2d-view" "" "v2d") ("3d-view" "" "v3d")
		 ("zt" "" "zt") ("zz2" "" "zz2"))
        (("ff" "" "ff") ("dyn-3" "" "dynmode3") ("nm" "" "nm") ("np" "" "np")
		 ("nn" "" "nn") ("nnn" "" "nnn") ("io1" "" "io1") ("io0" "" "io0")
         ("xx" "" "xx") ("yy" "" "yy") ("z1" "" "z1") ("z2" "" "z2") 
		 ("xy" "" "xy") ("uu" "" "uu") ("oo" "" "oo") ("www" "" "www"))
        (("xyz" "" "xyz") ("iso-sw" "" "vsw") ("iso-se" "" "vse") ("iso-nw" "" "vnw")
		 ("iso-ne" "" "vne")("top" "" "vtt") ("front" "" "vff") ("back" "" "vbb")
		 ("left" "" "vll") ("right" "" "vrr") ("vvv" "" "vvv") ("vhh" "" "vhh")
		 ("ws" "" "ws") ("vps" "" "vps") ("mtabs" "" "mtabs") ("`vbs1" "" "`vbs1")
         ("exp-cfg" "export radial menu config" "rmenuexport")
         ("imp-cfg" "import radial menu config" "rmenuimport")
         ("set-def" "lock current as permanent default" "rmenusetperm")
         ("rst-cfg" "reset to permanent/factory default" "rmenureset")
         ("fac-rst" "wipe all & restore factory default" "rmenufactory")
         ("." "" "") ("." "" "") ("." "" ""))
      )
    ))
  )

  ;; save & load config from support folder
  (defun save-db ( / f )
    (if (setq f (open cfg-file "w"))
      (progn
        (write-line "(setq menu-db '" f)
        (prin1 menu-db f)
        (write-line ")" f)
        (close f)
      )
    )
  )

  (if (findfile cfg-file)
    (load cfg-file)
  )
  ;; verify menu-db has the new 3-element format (label desc cmd)
  (if (not (and menu-db (listp menu-db) (assoc "main" menu-db) (>= (length (caadr (assoc "main" menu-db))) 3)))
    (progn (load-default-db) (save-db))
  )

  (defun str->cmdlist (str / pos res token)
    (setq str (vl-string-trim " " str))
    (while (setq pos (vl-string-search " " str))
      (setq token (substr str 1 pos)
            str   (vl-string-left-trim " " (substr str (+ pos 2))))
      (if (/= token "") (setq res (cons token res)))
    )
    (if (/= str "") (setq res (cons str res)))
    (reverse res)
  )

  (defun replace-nth (idx new-val lst / i res)
    (setq i 0)
    (foreach item lst
      (setq res (cons (if (= i idx) new-val item) res))
      (setq i (1+ i))
    )
    (reverse res)
  )

  (defun edit-sector (m-name info / r-num idx old-item old-lbl old-desc old-cmd new-lbl new-desc new-cmd new-entry m-data new-m-data)
    (setq r-num    (car info)
          idx      (cadr info)
          old-item (caddr info)
          old-lbl  (car old-item)
          old-desc (cadr old-item)
          old-cmd  (vl-string-trim " " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (cddr old-item))))
    )
    (setq new-lbl (getstring t (strcat "\nnew display label (enter . to clear slot) <" old-lbl ">: ")))
    (if (= new-lbl "") (setq new-lbl old-lbl))

    (if (= new-lbl ".")
      (setq new-entry '("." "" ""))
      (progn
        (setq new-cmd (getstring t (strcat "\nnew command or sequence (use @menu:name to link a dial) <" old-cmd ">: ")))
        (if (= new-cmd "") (setq new-cmd old-cmd))
        (setq new-desc (getstring t (strcat "\nnew description <" old-desc ">: ")))
        (if (= new-desc "") (setq new-desc old-desc))
        (setq new-entry (append (list new-lbl new-desc) (str->cmdlist new-cmd)))
      )
    )
    (setq m-data     (assoc m-name menu-db)
          new-m-data (replace-nth r-num (replace-nth idx new-entry (nth r-num m-data)) m-data)
          menu-db    (subst new-m-data m-data menu-db)
    )
    (save-db)
    (princ (strcat "\nsaved [" new-lbl "] -> " new-cmd " | " new-desc))
  )


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;part3
  ;; -------------------------------------------------------------------------
  ;; 3. graphics & hover engine
  ;; -------------------------------------------------------------------------
  (defun draw-circle (cen rad col)
    (entmakex (list '(0 . "circle") (cons 10 cen) (cons 40 rad) (cons 62 col)))
  )

  (defun draw-line (p1 p2 col)
    (entmakex (list '(0 . "line") (cons 10 p1) (cons 11 p2) (cons 62 col)))
  )

  (defun draw-label (cen txt hgt col)
    (if (and txt (/= txt "."))
      (entmakex
        (list '(0 . "text") (cons 10 cen) (cons 11 cen) (cons 40 hgt)
              (cons 1 txt) (cons 62 col) '(72 . 1) '(73 . 2))
      )
    )
  )

  (defun build-ring (items r-in r-out line-col txt-col / n step i a-start a-mid p1 p2 p-txt lbl-str use-col lbl-ent)
    (setq n (length items) step (/ (* 2.0 pi) n) i 0)
    (repeat n
      (setq a-start (- (* 0.5 pi) (* i step))
            a-mid   (- a-start (* 0.5 step))
            p1      (polar center a-start r-in)
            p2      (polar center a-start r-out)
            p-txt   (polar center a-mid (* 0.5 (+ r-in r-out)))
            lbl-str (car (nth i items))
            use-col (if (= (strcase lbl-str) "[back]") col-back txt-col)
      )
      (setq ents (cons (draw-line p1 p2 line-col) ents))
      (if (setq lbl-ent (draw-label p-txt lbl-str (* 0.125 (- r-out r-in)) use-col))
        (setq ents (cons lbl-ent ents))
      )
      (setq i (1+ i))
    )
  )

  (defun render-dial (menu-name / m-data)
    (redraw)
    (if ents (foreach e ents (if (and e (entget e)) (entdel e))))
    (setq ents         nil
          m-data       (assoc menu-name menu-db)
          ring1        (nth 1 m-data)
          ring2        (nth 2 m-data)
          ring3        (nth 3 m-data)
          has-ring3    (vl-some '(lambda (x) (/= (car x) ".")) ring3)
          active-max-r (if has-ring3 r-outer r-mid)
    )
    (setq ents (cons (draw-circle center r-dead col-grid) ents))
    (setq ents (cons (draw-circle center r-inner col-grid) ents))
    (setq ents (cons (draw-circle center r-mid col-grid) ents))
    (build-ring ring1 r-dead  r-inner col-grid col-r1)
    (build-ring ring2 r-inner r-mid   col-grid col-r2)
    (if has-ring3
      (progn
        (setq ents (cons (draw-circle center r-outer col-grid) ents))
        (build-ring ring3 r-mid r-outer col-grid col-r3)
      )
    )
  )

  (defun get-sector-info (pt allow-empty / d ang idx item)
    (setq d (distance center pt))
    (if (and (>= d r-dead) (<= d active-max-r))
      (progn
        (setq ang (rem (+ (- (* 0.5 pi) (angle center pt)) (* 2.0 pi)) (* 2.0 pi)))
        (cond
          ((< d r-inner) (setq idx (fix (/ ang (/ (* 2.0 pi) 8)))  item (nth idx ring1)))
          ((< d r-mid)   (setq idx (fix (/ ang (/ (* 2.0 pi) 16))) item (nth idx ring2)))
          (t             (setq idx (fix (/ ang (/ (* 2.0 pi) 24))) item (nth idx ring3)))
        )
        (if (or allow-empty (/= (car item) "."))
          (list (cond ((< d r-inner) 1) ((< d r-mid) 2) (t 3)) idx item)
          nil
        )
      )
      nil
    )
  )

  (defun draw-hover-wedge (ring-num idx / n r-in r-out step a1 a2 segs sub-step vecs k ang-a ang-b)
    (cond
      ((= ring-num 1) (setq n 8  r-in r-dead  r-out r-inner))
      ((= ring-num 2) (setq n 16 r-in r-inner r-out r-mid))
      ((= ring-num 3) (setq n 24 r-in r-mid   r-out r-outer))
    )
    (setq step     (/ (* 2.0 pi) n)
          a1       (- (* 0.5 pi) (* idx step))
          a2       (- a1 step)
          segs     8
          sub-step (/ (- a2 a1) segs)
          vecs     (list col-hover
                         (polar center a1 r-in) (polar center a1 r-out)
                         (polar center a2 r-in) (polar center a2 r-out))
          k        0
    )
    (repeat segs
      (setq ang-a (+ a1 (* k sub-step))
            ang-b (+ a1 (* (1+ k) sub-step))
            vecs  (append vecs
                          (list (polar center ang-a r-in)  (polar center ang-b r-in)
                                (polar center ang-a r-out) (polar center ang-b r-out)))
            k     (1+ k)
      )
    )
    (grvecs vecs)
  )

  ;; -------------------------------------------------------------------------
  ;; 4. main interaction loop
  ;; -------------------------------------------------------------------------
  (setq gr (grread t 15 0))
  (setq center (if (= (car gr) 5) (cadr gr) (getvar "viewctr")))

  (setq unit       (* 0.045 panel-scale (getvar "viewsize"))
        r-dead     (* 0.8 unit)
        r-inner    (* 2.6 unit)
        r-mid      (* 4.5 unit)
        r-outer    (* 6.4 unit)
        cur-menu   "main"
        loop       t
        last-hover nil
        last-pt    center
  )

  (render-dial cur-menu)
  (princ "\n[main] left-click: run | right-click on wedge: edit | right-click outside/esc: back/exit")

  (while loop
    (setq gr (grread t 15 0))
    (cond
      ((= (car gr) 5)
       (setq last-pt   (cadr gr)
             cur-hover (get-sector-info last-pt nil))
       (if (not (equal (list (car cur-hover) (cadr cur-hover))
                       (list (car last-hover) (cadr last-hover))))
         (progn
           (redraw)
           (if cur-hover
             (progn
               (draw-hover-wedge (car cur-hover) (cadr cur-hover))
               ;; format: [main] -> blk-0 (`b0) | description | right-click to edit
               (princ (strcat "\r[" cur-menu "] -> " (car (caddr cur-hover))
                              " (" (caddr (caddr cur-hover)) ") | "
                              (get-cmd-desc (caddr cur-hover))
                              " | right-click to edit          "))
             )
             (princ (strcat "\r[" cur-menu "] hover a sector (right-click any slot to edit)...                              "))
           )
           (setq last-hover cur-hover)
         )
       )
      )

      ;; left click -> switch menu or run command
      ((= (car gr) 3)
       (setq cur-hover (get-sector-info (cadr gr) nil))
       (if cur-hover
         (progn
           (setq chosen-item (caddr cur-hover))
           (if (= (substr (caddr chosen-item) 1 6) "@menu:")
             (progn
               (setq cur-menu   (substr (caddr chosen-item) 7)
                     last-hover nil
               )
               (render-dial cur-menu)
               (princ (strcat "\rswitched to [" cur-menu "] dial...                                              "))
             )
             (setq loop nil)
           )
         )
         (progn
           (setq loop nil chosen-item nil)
           (princ "\ncancelled.")
         )
       )
      )

      ;; right click -> customize wedge if inside wheel; otherwise back / cancel
      ((= (car gr) 25)
       (setq cur-hover (get-sector-info last-pt t))
       (if cur-hover
         (setq edit-target cur-hover
               loop        nil)
         (if (/= cur-menu "main")
           (progn
             (setq cur-menu "main" last-hover nil)
             (render-dial cur-menu)
             (princ "\rreturned to [main] dial...                                                     ")
           )
           (progn
             (setq loop nil chosen-item nil)
             (princ "\ncancelled.")
           )
         )
       )
      )

      ;; esc key -> go back to main or cancel
      ((and (= (car gr) 2) (= (cadr gr) 27))
       (if (/= cur-menu "main")
         (progn
           (setq cur-menu "main" last-hover nil)
           (render-dial cur-menu)
           (princ "\rreturned to [main] dial...                                                     ")
         )
         (progn
           (setq loop nil chosen-item nil)
           (princ "\ncancelled.")
         )
       )
      )
    )
  )

  ;; clean up graphics safely
  (redraw)
  (if ents (foreach e ents (if (and e (entget e)) (entdel e))))
  (setq ents nil)

  ;; run editor or execute command (command list starts at cddr now)
  (cond
    (edit-target
     (edit-sector cur-menu edit-target)
    )
    ((and chosen-item (/= (substr (caddr chosen-item) 1 6) "@menu:"))
     (setq cmd-str  (caddr chosen-item)
           lisp-sym (read (strcat "c:" cmd-str))
     )
     (princ (strcat "\nrunning: " cmd-str))
     (if (and (= (length (cddr chosen-item)) 1)
              (member (type (eval lisp-sym)) '(subr usubr)))
       (eval (list lisp-sym))
       (apply 'command (cddr chosen-item))
     )
    )
  )
  (princ)
)

;; -------------------------------------------------------------------------
;; 5. config management: export, import, set permanent default & reset
;; -------------------------------------------------------------------------

;; export current config to a chosen location
(defun c:rmenuexport ( / cfg-file dst-file )
  (setq cfg-file (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp"))
  (if (not (findfile cfg-file))
    (princ "\nno active radialmenuconfig.lsp found. run rmenu at least once first.")
    (if (setq dst-file (getfiled "export radial menu config" "radialmenubackup.lsp" "lsp" 1))
      (progn
        (if (findfile dst-file) (vl-file-delete dst-file))
        (if (vl-file-copy cfg-file dst-file)
          (princ (strcat "\n[rmenu] exported config to: " dst-file))
          (princ "\n[rmenu] error: could not write export file.")
        )
      )
    )
  )
  (princ)
)

;; import a saved config file and make it active
(defun c:rmenuimport ( / cfg-file src-file menu-db )
  (setq cfg-file (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp"))
  (if (setq src-file (getfiled "import radial menu config" "" "lsp" 0))
    (progn
      ;; validate that the chosen file actually contains a valid menu-db
      (load src-file)
      (if (and menu-db (listp menu-db) (assoc "main" menu-db))
        (progn
          (if (findfile cfg-file) (vl-file-delete cfg-file))
          (vl-file-copy src-file cfg-file)
          (princ (strcat "\n[rmenu] successfully imported: " src-file))
        )
        (princ "\n[rmenu] invalid file: selected .lsp does not contain a valid radial menu.")
      )
    )
  )
  (princ)
)

;; lock current customized menu as your permanent user default
(defun c:rmenusetperm ( / cfg-file perm-file )
  (setq cfg-file  (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp")
        perm-file (strcat (getvar "roamablerootprefix") "support\\radialmenuuserdefault.lsp")
  )
  (if (not (findfile cfg-file))
    (princ "\nno active radialmenuconfig.lsp found. run rmenu first.")
    (progn
      (if (findfile perm-file) (vl-file-delete perm-file))
      (if (vl-file-copy cfg-file perm-file)
        (princ "\n[rmenu] current layout locked as your permanent default! rmenureset will now restore this version.")
        (princ "\n[rmenu] error: could not save permanent default file.")
      )
    )
  )
  (princ)
)

;; reset to your permanent user default (if set), or fall back to factory defaults
(defun c:rmenureset ( / cfg-file perm-file )
  (setq cfg-file  (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp")
        perm-file (strcat (getvar "roamablerootprefix") "support\\radialmenuuserdefault.lsp")
  )
  (if (findfile cfg-file) (vl-file-delete cfg-file))
  (if (findfile perm-file)
    (progn
      (vl-file-copy perm-file cfg-file)
      (princ "\n[rmenu] restored to your permanent user default (radialmenuuserdefault.lsp).")
    )
    (princ "\n[rmenu] reset to original factory defaults. run rmenu to regenerate.")
  )
  (princ)
)

;; bypass permanent user default and restore original factory code layout
(defun c:rmenufactory ( / cfg-file perm-file )
  (setq cfg-file  (strcat (getvar "roamablerootprefix") "support\\radialmenuconfig.lsp")
        perm-file (strcat (getvar "roamablerootprefix") "support\\radialmenuuserdefault.lsp")
  )
  (if (findfile cfg-file)  (vl-file-delete cfg-file))
  (if (findfile perm-file) (vl-file-delete perm-file))
  (princ "\n[rmenu] all custom and permanent defaults wiped. run rmenu to load original factory layout.")
  (princ)
)



;;;;
;;;alias
(defun c:`lp () (c:rmenu))
(defun c:`lp0 () (c:rmenureset))