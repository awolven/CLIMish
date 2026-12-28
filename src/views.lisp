(in-package :climish)

(3dm.def::defkindmethod transform-coordinate ((vec :vec2) (node node-mixin))
  (transform-coordinate (vec3 (vx vec) (vy vec) 0) node))

(defun font-size (font)
  (3b-bmfont-common:size (slot-value font 'krma::data)))

(defun calc-text-size (string font)
  (let* ((data (font-data font))
	 (glyph-table (slot-value data '3b-bmfont-common::chars)))
    
    (loop for i from 0 below (length string)
	  with glyph = nil
	  with width
	  with height
	  with dx = 0.0f0
	  with x0
	  with y0
	  with x1
	  with y1
	  with min-x = 0.0f0
	  with max-x = 0.0f0
	  with min-y = 0.0f0
	  with max-y = 0.0f0
	  do (setq glyph (gethash (char string i) glyph-table))
	     (setq width (float (3b-bmfont:glyph-width glyph) 1.0f0))
	     (setq height (float (3b-bmfont:glyph-height glyph) 1.0f0))
	     (setq x0 (+ dx (3b-bmfont:glyph-xoffset glyph)))
	     (setq y0 (3b-bmfont:glyph-yoffset glyph))
	     (setq x1 (+ x0 width))
	     (setq y1 (+ y0 height))
	   
	     (setq min-x (min x0 min-x))
	     (setq max-x (max x1 max-x))
	     (setq min-y (min y0 min-y))
	     (setq max-y (max y1 max-y))

	     (incf dx (float (3b-bmfont:glyph-xadvance glyph) 1.0f0))
	  finally (return (values min-x min-y max-x max-y)))))

(defobject 2d-box-mixin ()
  :inputs
  ((x :visual (if (the parent) (send (the parent) x) 0))
   (y :visual (if (the parent) (send (the parent) y) 0))
   (width :visual (if (the parent) (send (the parent) width) 10))
   (height :visual (if (the parent) (send (the parent) height) 10)))

  :attributes
  ((x0 :uncached (the x))
   (y0 :uncached (the y))

   (x1 (+ (the x) (the width)))
   (y1 (+ (the y) (the height)))))

(defobject client-rect (2d-box-mixin)
  :attributes
  ((parent (the superior))))

(defobject view-mixin (2d-box-mixin node-mixin clui::window-mixin)
  
  :inputs
  ((parent (the superior))
   (window :defaulting)
   (style :visual :defaulting *style*)
   (font :visual (the style current-font))
   (color :visual (the style window-bg-color))
   (iconified? :visual nil)
   (focused? :visual nil)
   (focused-view nil)
   (base-view nil))

  :attributes
  ((elevation (if (the superior)
		  (1+ (the superior elevation))
		  0)))

  :components
  ((client-rect :type 'client-rect
		:eager t)))

(defmethod focused-view ((view view-mixin))
  (send view focused-view))

(defmethod application-frame ((view view-mixin))
  (application-frame (send view root parent)))

(defmethod application-frame ((frame application-frame-mixin))
  frame)

(defmethod window-display ((self view-mixin))
  (clui:window-display (application-frame self)))

;; pulled from hemlock-core/window.lisp
(defmethod hi::window-buffer (some-random-window)
  (declare (ignore some-random-window))
  nil)

(3dm.def::defkindmethod untransform-coordinate ((vec :vec3) (self view-mixin))
  (let ((vec4 (m* (vec4 (- (vx vec) (the x)) (- (vy vec) (the y)) (vz vec) 1) (the inverse-matrix))))
    (safe-euclid vec4)))

(3dm.def::defkindmethod untransform-global-coordinate ((vec :vec3) (self view-mixin))
  (let ((vec4 (m* (vec4 (- (vx vec) (the x)) (- (vy vec) (the y)) (vz vec) 1) (the inverse-global-matrix))))
    (safe-euclid vec4)))
		

(defmethod view-p (object)
  (declare (ignore object))
  nil)

(defmethod view-p ((object view-mixin))
  t)

(defobject group-owner-view-mixin (group-owner-mixin view-mixin))

(defobject border (selectable-mixin group-mixin view-mixin)
  :inputs
  ((color :visual (the style border-color))
   (border-size :visual 1)
   (base-elevation :visual 13)
 
   (x :visual
      (ecase (the index)
	((:west :north :south) (+ (the superior x) (- (/ (the border-size) 2))))
	((:east) (+ (the superior x) (the superior width) (- (/ (the border-size) 2))))))
   (y :visual
      (ecase (the index)
	((:west :east :north) (+ (the superior y) (- (/ (the border-size) 2))))
	((:south) (+ (the superior y) (the superior height) (- (/ (the border-size) 2))))))
   (width :visual
	  (ecase (the index)
	    ((:north :south) (+ (the border-size) (the superior width)))
	    ((:east :west) (the border-size))))
   (height :visual
	   (ecase (the index)
	     ((:north :south) (the border-size))
	     ((:east :west) (+ (the border-size) (the superior height))))))
  
  :attributes
  ((iconified? (the superior iconified?))
   (index (first (the indices)))
   (elevation (ecase (the index)
		((:north :south) (+ (the base-elevation) 1))
		((:east :west) (+ (the base-elevation) 0))))))

(defobject resize-border (border)
  :inputs
  ((color :visual #xffffff00)))

(defmethod clim:handle-event :around ((view view-mixin) (event clim:pointer-event))
  (setf (clim:pointer-event-native-x event) (clim:pointer-event-x event)
	(clim:pointer-event-native-y event) (clim:pointer-event-y event))
  (when (next-method-p)
    (call-next-method)))

(defmethod clim:handle-event ((self resize-border) (event clim:pointer-enter-event))
  (let* ((north-id (the root (resize-borders :north) object-id))
	 (south-id (the root (resize-borders :south) object-id))
	 (east-id (the root (resize-borders :east) object-id))
	 (west-id (the root (resize-borders :west) object-id))
	 (frame (application-frame self))
	 (hovered (focused-hovered-2d (krma::krma-select-box-2d frame) 0 0))
	 (cursor-class (when hovered
			 (cond ((find north-id hovered)
				(cond ((find west-id hovered) 'clui::resize-NW-cursor)
				      ((find east-id hovered) 'clui::resize-NE-cursor)				      
				      (t 'clui::resize-N-cursor)))
			       ((find south-id hovered)
				(cond ((find west-id hovered) 'clui::resize-SW-cursor)
				      ((find east-id hovered) 'clui::resize-SE-cursor)				      
				      (t 'clui::resize-S-cursor)))
			       ((find east-id hovered) 'clui::resize-E-cursor)
			       ((find west-id hovered) 'clui::resize-W-cursor)
			       (t nil)))))
    (when cursor-class
      (setf (clui::window-cursor (application-frame self))
	    (make-instance cursor-class :display (window-display frame))))))

(defmethod clim:handle-event ((self resize-border) (event clim:pointer-button-press-event))
  (let* ((north-id (the root (resize-borders :north) object-id))
	 (south-id (the root (resize-borders :south) object-id))
	 (east-id (the root (resize-borders :east) object-id))
	 (west-id (the root (resize-borders :west) object-id))
	 (frame (application-frame self))
	 (hovered (focused-hovered-2d (krma::krma-select-box-2d frame) 0 0))
	 (resize-mode (when hovered
			 (cond ((find north-id hovered)
				(cond ((find west-id hovered) :northwest)
				      ((find east-id hovered) :northeast)				      
				      (t :north)))
			       ((find south-id hovered)
				(cond ((find west-id hovered) :southwest)
				      ((find east-id hovered) :southeast)				      
				      (t :south)))
			       ((find east-id hovered) :east)
			       ((find west-id hovered) :west)
			       (t nil)))))
    (setf (resize-mode (the root)) resize-mode)
    (when resize-mode
      (setf (window-to-resize (application-frame self)) (the root)))
    (values)))







(defgeneric resize-window (window new-x new-y new-width new-height))



(defmethod clim:handle-event ((self resize-border) (event clim:pointer-exit-event))
  (setf (clui::window-cursor (application-frame self)) (make-instance 'clui::arrow-cursor :display (window-display self)))
  (values))

#+NOMORE
(defmethod rm-draw-node ((self resize-border))
  (unless (the iconified?)
    (let ((scene (the scene)))
      (push
       (scene-add-filled-2d-rectangle-list-primitive
	scene (the group) nil (the color)
	(list (the x0) (the y0) (the x1) (the y1))
	(the object-id)
	(the elevation))
       (the primitive-handles)))))

(defmethod gfx::scene-add-trivial (scene (self resize-border) dr &key &allow-other-keys)
  (unless (the iconified?)
    (push
     (scene-add-filled-2d-rectangle-list-primitive
      scene (the group) nil (the color)
      (list (the x0) (the y0) (the x1) (the y1))
      (the object-id)
      (the elevation))
     (gfx::display-record-primitives dr)))
  (values))
  

#+NOMORE
(defmethod rm-draw-node ((self border))
  (unless (the iconified?)
    (let ((scene (the scene)))
      (push
       (scene-add-filled-2d-rectangle-list-primitive
	scene (the group) nil (the color)
	(list (the x0) (the y0) (the x1) (the y1))
	(if (typep (the root (resize-borders (the index))) 'null-object)
	    0
	    (the root (resize-borders (the index)) object-id))
	(the elevation))
       (the primitive-handles)))))

(defmethod gfx::scene-add-trivial (scene (self border) dr &key &allow-other-keys)
  (unless (the iconified?)
    (push
       (scene-add-filled-2d-rectangle-list-primitive
	scene (the group) nil (the color)
	(list (the x0) (the y0) (the x1) (the y1))
	(if (typep (the root (resize-borders (the index))) 'null-object)
	    0
	    (the root (resize-borders (the index)) object-id))
	(the elevation))
       (gfx::display-record-primitives dr)))
  (values))
    
    



(defobject button-mixin (selectable-mixin group-mixin view-mixin)
  :inputs
  ((size :visual))
  
  :attributes
  ((center-x (/ (+ (the x0) (the x1)) 2))
   (center-y (/ (+ (the y0) (the y1)) 2))
   (width (+ (the size) (* 2 (the style frame-padding-x))))
   (height (+ (the size) (* 2 (the style frame-padding-y))))))




(defobject iconify-button (button-mixin)
  :inputs
  ((value t)))

(defobject window-iconify-button (iconify-button)
  :attributes
  ((value :eager (the window iconified?))))

(defobject close-button (button-mixin)
  :attributes
  ((cross-extent (1- (* (the size) 0.5 0.7071)))))

(defobject window-close-button (close-button))

(defobject transparency-button (button-mixin)
  :inputs
  ((opaque? :visual t)))

(defobject window-transparency-button (transparency-button))

(defobject menu-bar (selectable-mixin group-mixin view-mixin))


(defobject title-bar (selectable-mixin group-mixin view-mixin)

  :inputs
  ((title :visual)
   (button-size :visual)

   (transparency-button? :visual t)
   (iconify-button? :visual t)
   (close-button? :visual t))
  
  :attributes
  ((height (the style title-bar-height))

   (iconified? (the window iconified?))
   
   (pad-left (+ (the style frame-padding-x) (if (eq (the style window-menu-button-position) :left)
						  (the button-size)
						  0)))
   (pad-right (the style frame-padding-x))

   (title-bar-color :uncached (if (the iconified?)
				  (if (the window focused?) (the style title-bg-active-color) (the style title-bg-collapsed-color))
				  (if (the window focused?) (the style title-bg-active-color) (the style title-bg-color)))))
  
  :components
  ((close-button :type (if (the close-button?) 'window-close-button 'null-object)
		 :eager t
		 group (the group)
		 size (the button-size)
		 x (- (the x1)
			   (the button-size)
			   (* 2 (the style frame-padding-x))))

   (iconify-button :type (if (the iconify-button?) 'window-iconify-button 'null-object)
		   :eager t
		    group (the group)
		    size (the button-size)
		    x (ecase (the style window-menu-button-position)
			     (:left 0)
			     (:right (- (the x1)
					(if (the close-button?)
					    (* 2 (the button-size))
					    (the button-size))
					4
					(* 2 (the style frame-padding-x))))))
   (transparency-button :type (if (the transparency-button?) 'window-transparency-button 'null-object)
			:eager t
			group (the group)
			size (the button-size)
			x (ecase (the style window-menu-button-position)
			     (:left 0)
			     (:right (- (the x1)
					(if (the close-button?)
					    (* 3 (the button-size))
					    (* 2 (the button-size)))
					(if (the close-button?)
					    8 4)				
					(* 2 (the style frame-padding-x))))))))

(defmethod clim:handle-event :after ((self title-bar) (event clim:pointer-button-release-event))

  (setf (window-to-drag (application-frame self)) nil)
  
  (values))

#+NOMORE
(defmethod rm-draw-node ((self title-bar))
  (let* ((scene (the scene))
	 (style (the style))
	 (window (the window))
	 (group (the group)))

    (push
     (scene-add-filled-2d-rectangle-list-primitive
      scene group nil (the title-bar-color)
      (list (the x0) (the y0) (the x1) (the y1))
      (the object-id)
      (the elevation))
     (the primitive-handles))

    (let ((layout-r-x0 (+ (the x0) (send style frame-padding-x)))
	  (layout-r-y0 (the y0)))

      (push (scene-add-text-primitive
	     scene group nil (send style current-font) (send style text-color) layout-r-x0 layout-r-y0
	     (send window title)
	     (the object-id)
	     (1+ (the elevation)))
	    (the primitive-handles)))))

(defmethod gfx::scene-add-trivial (scene (self title-bar) dr &key &allow-other-keys)
  (let* ((style (the style))
	 (window (the window))
	 (group (the group)))

    (push
     (scene-add-filled-2d-rectangle-list-primitive
      scene group nil (the title-bar-color)
      (list (the x0) (the y0) (the x1) (the y1))
      (the object-id)
      (the elevation))
     (gfx::display-record-primitives dr))

    (let ((layout-r-x0 (+ (the x0) (send style frame-padding-x)))
	  (layout-r-y0 (the y0)))

      (push (scene-add-text-primitive
	     scene group nil (send style current-font) (send style text-color) layout-r-x0 layout-r-y0
	     (send window title)
	     (the object-id)
	     (1+ (the elevation)))
	    (gfx::display-record-primitives dr)))
    (values)))
  

(defclass ring-element-mixin ()
  ((next :initform nil :accessor next)
   (prev :initform nil :accessor prev)))

(defun ring-initialize (new-element)
  (setf (next new-element) new-element)
  (setf (prev new-element) new-element)
  (values))

(defun ring-link-new-element-at-start (new start)
  (let ((last (prev start)))
    (setf (next new) start)
    (setf (prev new) last)
    (setf (prev start) new)
    (setf (next last) new))
  (values))

(defun ring-remove-element (element)
  (setf (next (prev element)) (next element))
  (setf (prev (next element)) (prev element))
  (values))
  

(defobject homemade-window-mixin (ring-element-mixin selectable-mixin group-owner-view-mixin)
  :metaclass homemade-window-class

  
  :slots
  ((command-table :initform (make-hash-table :test #'eq) :reader command-table)
   (command-continuation :initform nil :accessor window-command-continuation)
   (resize-mode :initform nil :accessor resize-mode))

  :inputs
  ((parent (main-window clim:*default-frame-manager*))
   (resizable? :visual t)
   (menu-bar? :visual nil)
   (scrollbar-x? :visual nil)
   (scrollbar-y? :visual nil)
   (title-bar? :visual t)
   (iconify-button? :visual t)
   (close-button? :visual t)
   (transparency-button? :visual t)
   (rounding? :visual nil)
   (alpha :visual 0.7)
   
   (window self)
   (base-view self)
   
   (title :visual "krma")

   (border-size :visual 1)

   (x :visual 0)
   (y :visual 0)
   (width :visual (the style default-initial-window-width))
   (height :visual (the style default-initial-window-height)))

  :attributes
  ((opaque? (if (the title-bar transparency-button?)
		(the title-bar transparency-button opaque?)
		t))
   (z-index :modifiable 0)
   (elevation 0)
   (border-indices '((:north) (:south) (:east) (:west)))

   (base-z (* (the z-index) krma::+view-depth+))

   (translation-matrix
    (let* ((origin (the origin))
	   (x (vx origin))
	   (y (vy origin))
	   (z (the base-z)))
      (mat4 1 0 0 x
	    0 1 0 y
	    0 0 1 z
	    0 0 0 1)))

   (focused-view :modifiable self))

  :components
  ((client-rect :type 'client-rect
		:eager t
		y (if (the title-bar?) (the title-bar y1) (the y))
		height (if (the title-bar?) (- (the height) (the title-bar height)) (the height)))

   (title-bar :type (if (the title-bar?) 'title-bar 'null-object)
	      :eager t
	      title (the title)
	      iconify-button? (the iconify-button?)
	      close-button? (the close-button?)
	      transparency-button? (the transparency-button?)
	      button-size (font-size (the font)))

   (menu-bar :type (if (the menu-bar?) 'menu-bar 'null-object)
	     :eager t)

   (resize-borders :type (if (the resizable?) 'resize-border 'null-object)
		   :eager t
		   :aggregate (:indices (the border-indices))
		   border-size 6
		   base-elevation (+ (the elevation) 11))

   (border :type 'border
	   :eager t 
	   :aggregate (:indices (the border-indices))
	   border-size 2
	   base-elevation (+ (the elevation) 13))

   (horizontal-scrollbar :type (if (the scrollbar-x?) 'scrollbar 'null-object)
			 :eager t 
			 axis :horizontal)

   (vertical-scrollbar :type (if (the scrollbar-y?) 'scrollbar 'null-object)
		       :eager t
		       axis :vertical)))



(defmethod resize-window ((window homemade-window-mixin) new-x new-y new-width new-height)
  (clui:set-window-size window new-width new-height)
  (clui:set-window-position window new-x new-y)
  ;;(adhoc-scene-graph::rm-redraw-node-recursively window)
  (gfx::scene-update (send window krma::scene) window)
  (values))

(defmethod node-parent ((self homemade-window-mixin))
  ;; node-parent ::= node in the scene graph
  (the scene))

(defmethod window-parent ((self homemade-window-mixin))
  (the parent))




(defmethod clim:handle-event ((self title-bar) (event clim:pointer-motion-event))
  (let ((last-event (clui::display-last-event (window-display self))))
    
    (when (and (typep last-event 'clui::pointer-button-press-event-mixin)
	       (eq clui::+pointer-left-button+ (clui::input-event-code last-event)))
      
	  (setf (window-to-drag (application-frame self)) (the window))
	  (setf (window-maybe-drag (application-frame self)) nil)
	  
	  (change-class event 'clui::pointer-button-hold-and-drag-event-mixin)
	  
	  (setf (clui::pointer-drag-delta-x event) (- (clim:pointer-event-x event)
						      (clim:pointer-event-x last-event)))
	  
	  (setf (clui::pointer-drag-delta-y event) (- (clim:pointer-event-y event)
						      (clim:pointer-event-y last-event)))
	  
	  (clim:handle-event (application-frame self) event))
    
    (values)))



(defmethod window-cursor-position ((self view-mixin))
  (multiple-value-bind (x y) (window-cursor-position (application-frame self))
    (let ((coord (untransform-global-coordinate (vec3 x y 0) self)))
      (values (vx coord) (vy coord)))
    (values x y)))
      

(defmethod destroy-window ((homemade-window homemade-window-mixin))
  (let ((scene (send homemade-window scene)))
    (gfx::scene-erase scene homemade-window)
    (ring-remove-element homemade-window)
    ;; remove the graphical representation from the draw-lists
    (setf (krma::node-children scene)
	  (fset:less (krma::node-children scene) homemade-window))
    (when (eq homemade-window (focused-window (application-frame homemade-window)))
      (unfocus-window homemade-window))
    (forget-object-recursively homemade-window)
    (when (fset:empty? (krma::node-children scene))
      (setf (krma::immediate-mode-work-function-1 (window-display homemade-window)) nil))
    (values)))

(defmethod clim:handle-event ((button close-button) (event clim:pointer-button-press-event))
  (let ((homemade-window (send button window)))
    (destroy-window homemade-window)))

(defmethod clim:handle-event ((self transparency-button) (event clim:pointer-button-press-event))
  (if (the opaque?)
      (setf (the opaque?) nil)
      (setf (the opaque?) t))
  (values))

(defmethod clim:handle-event ((button window-iconify-button) (event clim:pointer-button-press-event))
  (if (send button window iconified?)
      (setf (send button window iconified?) nil)
      (setf (send button window iconified?) t)))


(defmethod clui::window-p ((window homemade-window-mixin))
  t)

(defmethod %focus-window ((self homemade-window-mixin))
  (if (the iconified?)
      (progn (setf (the iconified?) nil)
	     (focus-window self))
      (let ((scene (the scene)))
	(let ((siblings
		(fset:convert
		 'list
		 (fset:less (fset:filter #'(lambda (node)
					     (typep node 'homemade-window-mixin))
					 (krma::node-children scene))
			    self))))
	  (setq siblings (sort siblings #'< :key #'(lambda (self) (the z-index))))
	  (loop for i from 0
		for sibling in siblings
		do (ignore-errors (setf (send sibling z-index) i))
		finally (ignore-errors (setf (the z-index) (length siblings)))
		#+WAS(mapcar #'rm-redraw-node-recursively (nconc siblings (list self)))
		     (setf (focused-window (application-frame self)) self))
	  (unless (typep self 'context-menu)
	    (climish::compute-applicable-commands (application-frame self)))
	  (values)))))

(defmethod %focus-window ((self application-frame-mixin))
  (setf (focused-window self) self)
  (values))  

(defmethod %unfocus-window ((self homemade-window-mixin))
  (when (eq (focused-window (application-frame self)) self)
    (setf (focused-window (application-frame self))
	  (or (unless (eq (prev self) self) ;; only one window and it's me.
		(prev self))
	      (application-frame self)))
    (compute-applicable-commands (application-frame self))))

(defmethod clui:focus-window ((self homemade-window-mixin))
  (unless (eq self (focused-window (application-frame self)))
    (%focus-window self))
  (values))

(defmethod clui:focus-window ((self application-frame-mixin))
  (%focus-window self))

(defmethod clui::unfocus-window ((self homemade-window-mixin))
  (%unfocus-window self)
  (values))

(defmethod clui::iconify-window ((self homemade-window-mixin))
  (setf (the iconified?) t)
  (values))

(defmethod clui::restore-window ((self homemade-window-mixin))
  (when (the iconified? t)
    (setf (the iconified?) nil))
  (values))

(defmethod clui::window-iconified? ((self homemade-window-mixin))
  (the iconified?))

(defmethod (setf clui::window-iconified?) (value (self homemade-window-mixin))
  (setf (the iconified?) (and value t)))

(defmethod clui:window-position ((self view-mixin))
  (let* ((vec4 (m* (vec4 (the x) (the y) 0 1) (the matrix)))
	 (vec3 (safe-euclid vec4)))
    (values (vx vec3) (vy vec3) (vz vec3))))

(defmethod global-window-position ((self view-mixin))
  (let* ((vec4 (m* (vec4 (the x) (the y) 0 1) (the global-matrix)))
	 (vec3 (safe-euclid vec4)))
    (values (vx vec3) (vy vec3) (vz vec3))))
    
(defmethod clui:set-window-position ((self view-mixin) x y)
  (setf (the origin) (vec3 (- x (the x)) (- y (the y)) 0))
  (values))

(defmethod clui:set-window-position ((self group-owner-view-mixin) x y)
  (let* ((dx (- x (the x)))
	 (dy (- y (the y)))
	 (vec3 (vec3 dx dy 0)))
    (setf (the origin) vec3)
    (values)))      
  
(defmethod clui:window-size ((self view-mixin))
  (values (the width) (the height)))

(defmethod clui:set-window-size ((self group-owner-view-mixin) (width real) (height real))
  (setf (the width) width
	(the height) height)
  (values))

(3dm.def::defkindmethod transform-coordinate ((vec :vec2) (view view-mixin))
  (transform-coordinate (vec3 (vx vec) (vy vec) 0) view))

(defmethod initialize-instance :around ((self homemade-window-mixin) &rest initargs)
  (declare (ignore initargs))

  (call-next-method)
  
  (let ((highest-z-index 0)
	(siblings (fset:filter #'(lambda (thing)
				   (typep thing 'homemade-window-mixin))
			       (krma::node-children (the scene)))))
    
    (setq highest-z-index
	  (fset:reduce #'max siblings
		       :key #'(lambda (part)
				(the-part z-index))
		       :initial-value highest-z-index))
    
    
    (setf (the z-index) (1+ highest-z-index))
    
    #+NIL
    ;; moved to initialize-instance :around (node-mixin)
    (setf (krma::node-children (the scene))
	  (append (krma::node-children (the scene)) (list self)))

    (if (typep self 'echo-area-window)
	
	(ring-initialize self)
	
	(ring-link-new-element-at-start self *echo-area-window*))
    
    #+NOTYET
    (unless (typep self 'echo-area-window)
      (let ((basket (adhoc::slot-basket self 'adhoc-scene-graph::origin)))
	(let ((prev (prev self)))
	  (unless (eq :set (adhoc::basket-status basket))
	    (if (eq prev *echo-area-window*)
		(set-window-position self 40 30)
		(multiple-value-bind (x y) (window-position prev)
		  (set-window-position self (+ x 40) (+ y 30))))))))

    self))



#+NOMORE
(defmethod rm-draw-node ((self homemade-window-mixin))
  
  (unless (the iconified?)
    (let* ((scene (the scene))
	   (group (the group))
	   (color (copy-seq (the color))))
      (when (the title-bar?)
	(when (the title-bar transparency-button?)
	  (when (the opaque?)
	    (setf (aref color 3) 1.0f0))))
      ;; draw window background
      (push (scene-add-filled-2d-rectangle-list-primitive
	     scene group nil color
	     (list (the x0) (if (the title-bar?) (the title-bar y1) (the y0)) (the x1) (the y1))
	     (the object-id)
	     (the elevation))
	    (the primitive-handles))))
  (values))

(defmethod gfx::scene-add-trivial (scene (self homemade-window-mixin) dr &key &allow-other-keys)
  (unless (the iconified?)
    (let* ((group (the group))
	   (color (copy-seq (the color))))
      (when (the title-bar?)
	(when (the title-bar transparency-button?)
	  (when (the opaque?)
	    (setf (aref color 3) 1.0f0))))
      ;; draw window background
      (push (scene-add-filled-2d-rectangle-list-primitive
	     scene group nil color
	     (list (the x0) (if (the title-bar?) (the title-bar y1) (the y0)) (the x1) (the y1))
	     (the object-id)
	     (the elevation))
	    (gfx::display-record-primitives dr))))
  (values))
  
      

  

#+NOTYET
(defun get-window-scrollbar-box (window &optional (axis :vertical))
  (let* ((box-x0 (box-x0 window))
	 (box-y0 (box-y0 window))
	 (box-x1 (box-x1 window))
	 (box-y1 (box-y1 window))
	 (client-rect (window-client-rect window))
	 (client-x0 (box-x0 client-box))
	 (client-y0 (box-y0 client-box))
	 (client-x1 (box-x1 client-box))
	 (client-y1 (box-y1 client-box))
	 (border-size (window-border-size window))
	 (scrollbar-size (if (eq axis :horizontal)
			     (elt (window-scrollbar-sizes window) 0)
			     (elt (window-scrollbar-sizes window) 1))))
    (case axis
      (:horizontal (values client-x0 (max box-y0 (- box-y1 border-size scrollbar-size))
			   client-x1 box-y1))
      (otherwise
       (unless (eq axis :vertical)
	 (warn "`axis' ~S is not valid, wanted :horizontal or :vertical" axis))
       (values (max box-x0 (- box-x1 border-size scrollbar-size)) client-y0
	       box-x1 client-y1)))))

#+NOTYET
(defun add-scrollbar (scrollbar axis &key (style *style*))
  (let* ((window (send scrollbar window))
	 (scene (node-scene scrollbar))
	 (group (object-group scrollbar))
	 (client-rect (window-client-rect window))
	 (size-avail (if (eq axis :horizontal)
			 (- (box-x1 client-box)
			    (box-x0 client-rect))
			 (- (box-y1 client-rect)
			    (box-y0 client-rect))))
	 (size-contents (if (eq axis :horizontal)
			    (+ size-avail (* 2.0f0 (elt (window-padding window) 0)))
			    (+ size-avail (* 2.0f0 (elt (window-padding window) 1))))))
    (multiple-value-bind (bb-x0 bb-y0 bb-x1 bb-y1)
	(get-window-scrollbar-rect window axis)
      (scene-add-scrollbar scene group bb-x0 bb-y0 bb-x1 bb-y1
			   window
			   axis
			   (if (eq axis :horizontal)
			       (elt (scroll-amount window) 0)
			       (elt (scroll-amount window) 1))
			   size-avail size-contents
			   :style style))))

#+NOTYET
(defun scene-add-scrollbar (scene group bb-x0 bb-y0 bb-x1 bb-y1 window axis scroll-amount size-avail size-contents &key (style *style*))
  (let ((frame-width (- bb-x1 bb-x0))
	(frame-height (- bb-y1 bb-y0))
	(font-size (font-size (current-font style))))

    (unless (and (plusp frame-width) (plusp frame-height))
      (warn "invalid scrollbar size: ~S X ~S" frame-width frame-height)
      (return-from scene-add-scrollbar-1 (values)))

    (let ((alpha 1.0f0))
      (when (and (eq axis :vertical) (< frame-height (+ font-size (* 2.0f0 (frame-padding-y style)))))
	(setq alpha (saturate (/ (- frame-height font-size) (* 2.0f0 (frame-padding-y style)))))))
    (unless (plusp alpha)
      (return-from scene-add-scrollbar-1 (values)))

    (let ((allow-interaction? )))))
								     


			    
#+NOMORE
(defmethod rm-draw-node ((self close-button))
  (let* ((scene (the scene))
	 (style (the style))
	 (font-size (font-size (send style current-font)))
	 (cross-color (send style text-color))
	 (object-id (the object-id))
	 (group (the group))
	 (elevation (the elevation))
	 (hovered? (the hovered?)))

    (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						(the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						12
						object-id
						elevation)
	  (the primitive-handles))

    (let ((cross-extent (the cross-extent)))
      (push (scene-add-2d-line-primitive scene group nil 2.0f0 cross-color
					 (+ (the center-x) cross-extent)
					 (+ (the center-y) cross-extent)
					 (- (the center-x) cross-extent)
					 (- (the center-y) cross-extent)
					 object-id
					 (1+ elevation))
	    (the primitive-handles))
    
      (push (scene-add-2d-line-primitive scene group nil 2.0f0 cross-color
					 (+ (the center-x) cross-extent)
					 (- (the center-y) cross-extent)
					 (- (the center-x) cross-extent)
					 (+ (the center-y) cross-extent)
					 object-id
					 (1+ elevation))
	    (the primitive-handles)))

    (values)))

(defmethod gfx::scene-add-trivial (scene (self close-button) dr &key &allow-other-keys)
  (let* ((style (the style))
	 (font-size (font-size (send style current-font)))
	 (cross-color (send style text-color))
	 (object-id (the object-id))
	 (group (the group))
	 (elevation (the elevation))
	 (hovered? (the hovered?)))

    (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						(the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						12
						object-id
						elevation)
	  (gfx::display-record-primitives dr))

    (let ((cross-extent (the cross-extent)))
      (push (scene-add-2d-line-primitive scene group nil 2.0f0 cross-color
					 (+ (the center-x) cross-extent)
					 (+ (the center-y) cross-extent)
					 (- (the center-x) cross-extent)
					 (- (the center-y) cross-extent)
					 object-id
					 (1+ elevation))
	    (gfx::display-record-primitives dr))
    
      (push (scene-add-2d-line-primitive scene group nil 2.0f0 cross-color
					 (+ (the center-x) cross-extent)
					 (- (the center-y) cross-extent)
					 (- (the center-x) cross-extent)
					 (+ (the center-y) cross-extent)
					 object-id
					 (1+ elevation))
	    (gfx::display-record-primitives dr)))

    (values)))
  

#+NOMORE
(defmethod rm-draw-node ((self transparency-button))
  (let* ((scene (the scene))
	 (style (the style))
	 (font-size (font-size (send style current-font)))
	 (cross-color (send style text-color))
	 (object-id (the object-id))
	 (group (the group))
	 (elevation (the elevation))
	 (hovered? (the hovered?)))

    (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						(the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						12
						object-id
						elevation)
	  (the primitive-handles))

    (let ((side-extent (max 2.0f0 (1+ (* 0.33f0 font-size))))
	  (side-extent2 (max 2.0f0 (1+ (* 0.22f0 font-size)))))
      (push (scene-add-2d-rectangle-primitive scene group nil 2.0f0 cross-color
					 (- (the center-x) side-extent)
					 (- (the center-y) side-extent)
					 (+ (the center-x) side-extent)
					 (+ (the center-y) side-extent)
					 object-id
					 (1+ elevation))
	    (the primitive-handles))

      (when (the opaque?)
	(push (scene-add-filled-2d-rectangle-list-primitive
	       scene group nil cross-color
	       (list (- (the center-x) side-extent2)
		     (- (the center-y) side-extent2)
		     (+ (the center-x) side-extent2)
		     (+ (the center-y) side-extent2))
	       object-id
	       (1+ elevation))
	    (the primitive-handles)))

      
      #+NIL
      (push (scene-add-2d-line-primitive scene group nil 2.0f0 cross-color
					 (- (the center-x) (max 2.0f0 (1+ (* 0.5f0 font-size))))
					 (- (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size))))
					 (+ (the center-x) (max 2.0f0 (1+ (* 0.5f0 font-size))))
					 (- (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size))))
					 object-id
					 (1+ elevation))
	    (the primitive-handles)))

    (values)))

(defmethod gfx::scene-add-trivial (scene (self transparency-button) dr &key &allow-other-keys)
  (let* ((style (the style))
	 (font-size (font-size (send style current-font)))
	 (cross-color (send style text-color))
	 (object-id (the object-id))
	 (group (the group))
	 (elevation (the elevation))
	 (hovered? (the hovered?)))

    (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						(the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						12
						object-id
						elevation)
	  (gfx::display-record-primitives dr))

    (let ((side-extent (max 2.0f0 (1+ (* 0.33f0 font-size))))
	  (side-extent2 (max 2.0f0 (1+ (* 0.22f0 font-size)))))
      (push (scene-add-2d-rectangle-primitive scene group nil 2.0f0 cross-color
					 (- (the center-x) side-extent)
					 (- (the center-y) side-extent)
					 (+ (the center-x) side-extent)
					 (+ (the center-y) side-extent)
					 object-id
					 (1+ elevation))
	    (gfx::display-record-primitives dr))

      (when (the opaque?)
	(push (scene-add-filled-2d-rectangle-list-primitive
	       scene group nil cross-color
	       (list (- (the center-x) side-extent2)
		     (- (the center-y) side-extent2)
		     (+ (the center-x) side-extent2)
		     (+ (the center-y) side-extent2))
	       object-id
	       (1+ elevation))
	      (gfx::display-record-primitives dr)))
      )

    (values)))

(defun scene-add-arrow (scene group pos-x pos-y color dir scale object-id elevation &key (style *style*))
  (let* ((h (font-size (send style current-font)))
	 (r (* h 0.40f0 scale))
	 (center-x (+ pos-x (* h 0.50f0)))
	 (center-y (+ pos-y (* h 0.50f0 scale)))
	 (a-x)
	 (a-y)
	 (b-x)
	 (b-y)
	 (c-x)
	 (c-y))

    (case dir
      ((:up :down)
       (when (eq dir :up) (setq r (- r)))
       (setq a-x 0.0f0
	     a-y (*  0.750 r)
	     b-x (* -0.866 r)
	     b-y (* -0.750 r)
	     c-x (*  0.866 r)
	     c-y (* -0.750 r)))
      ((:left :right)
       (when (eq dir :left) (setq r (- r)))
       (setq a-x (*  0.750 r)
	     a-y 0.0f0
	     b-x (* -0.750 r)
	     b-y (*  0.866 r)
	     c-x (* -0.750 r)
	     c-y (* -0.866 r)))
      (otherwise
       (warn "argument `dir' is not valid: ~S, needs to be :up, :down, :left, :right" dir)
       (setq a-x 0.0f0
	     a-y (*  0.750 r)
	     b-x (* -0.866 r)
	     b-y (* -0.750 r)
	     c-x (*  0.866 r)
	     c-y (* -0.750 r)))) ;; down

    (scene-add-filled-2d-triangle-list-primitive
     scene group nil color
     (list (+ center-x a-x) (+ center-y a-y)
	   (+ center-x b-x) (+ center-y b-y)
	   (+ center-x c-x) (+ center-y c-y))
     object-id
     elevation)))

(defun scene-add-arrow-pointing-at (scene group pos-x pos-y half-size-x half-size-y color dir &optional (object-id 0) (elevation 0))
  (let ((a-x)
	(a-y)
	(b-x)
	(b-y))
    
    (case dir
      (:left
       (setq a-x (+ pos-x half-size-x))
       (setq a-y (- pos-y half-size-y))
       (setq b-x (+ pos-x half-size-x))
       (setq b-y (+ pos-y half-size-y)))
      (:right
       (setq a-x (- pos-x half-size-x))
       (setq a-y (+ pos-y half-size-y))
       (setq b-x (- pos-x half-size-x))
       (setq b-y (- pos-y half-size-y)))
      (:up
       (setq a-x (+ pos-x half-size-x))
       (setq a-y (+ pos-y half-size-y))
       (setq b-x (- pos-x half-size-x))
       (setq b-y (+ pos-y half-size-y)))
      (otherwise
       (unless (eq dir :down)
	 (warn "argument `dir' is not valid: ~S, needs to be :up, :down, :left, :right" dir))
       (setq a-x (- pos-x half-size-x))
       (setq a-y (- pos-y half-size-y))
       (setq b-x (+ pos-x half-size-x))
       (setq b-y (- pos-y half-size-y))))

    (scene-add-filled-2d-triangle-list-primitive
     scene group nil color
     (list a-x a-y
	   b-x b-y
	   pos-x pos-y)
     object-id
     elevation)))    

(defun scene-add-arrow-dock-menu (scene group p-min-x p-min-y size color object-id elevation &key (style *style*))
  (declare (ignorable style))
  (scene-add-filled-2d-rectangle-list-primitive
   scene group nil color
   (list (+ p-min-x (* size 0.10f0))
	 (+ p-min-y (* size 0.15f0))
	 (+ p-min-x (* size 0.70f0))
	 (+ p-min-y (* size 0.30f0)))
   object-id
   elevation)
  (scene-add-arrow-pointing-at scene group
			       (+ p-min-x (* size 0.40f0))
			       (+ p-min-y (* size 0.85f0))
			       (* size 0.30f0)
			       (* size 0.40f0)
			       color
			       :down
			       object-id
			       elevation))  

#+NOMORE
(defmethod rm-draw-node ((self iconify-button))

  (when (the visible?)
    (let* ((scene (the scene))
	   (style (the style))
	   (font-size (font-size (send style current-font)))
	   (text-col (send style text-color))
	   (object-id (the object-id))
	   (group (the group))
	   (elevation (the elevation))
	   (hovered? (the hovered?))
	   (dock-node? nil))

      (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						  (the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						  12
						  object-id
						  elevation)
	    (the primitive-handles))

      (if dock-node?
	  (push (scene-add-arrow-dock-menu scene group
					   (+ (the x) (send style frame-padding-x))
					   (+ (the y) (send style frame-padding-y))
					   (font-size (send style current-font))
					   text-col
					   object-id
					   (1+ elevation)
					   :style style)
		(the primitive-handles))
	  (push (scene-add-arrow scene group
				 (+ (the x) (send style frame-padding-x))
				 (+ (the y) (send style frame-padding-y))
				 text-col (if (the value) :right :down)
				 1.0f0
				 object-id
				 (1+ elevation)
				 :style style)
		(the primitive-handles)))))
  (values))

(defmethod gfx::scene-add-trivial (scene (self iconify-button) dr &key &allow-other-keys)
  (let* ((style (the style))
	 (font-size (font-size (send style current-font)))
	 (text-col (send style text-color))
	 (object-id (the object-id))
	 (group (the group))
	 (elevation (the elevation))
	 (hovered? (the hovered?))
	 (dock-node? nil))

    (push (scene-add-filled-2d-circle-primitive scene group nil (if hovered? (send style button-hovered-color) 0)
						(the center-x) (the center-y) (max 2.0f0 (1+ (* 0.5f0 font-size)))
						12
						object-id
						elevation)
	  (gfx::display-record-primitives dr))

    (if dock-node?
	(push (scene-add-arrow-dock-menu scene group
					 (+ (the x) (send style frame-padding-x))
					 (+ (the y) (send style frame-padding-y))
					 (font-size (send style current-font))
					 text-col
					 object-id
					 (1+ elevation)
					 :style style)
	      (gfx::display-record-primitives dr))
	(push (scene-add-arrow scene group
			       (+ (the x) (send style frame-padding-x))
			       (+ (the y) (send style frame-padding-y))
			       text-col (if (the value) :right :down)
			       1.0f0
			       object-id
			       (1+ elevation)
			       :style style)
	      (gfx::display-record-primitives dr))))
  (values))
  

#+NOTYET
(defmethod rm-draw-node ((menu-bar menu-bar))
  (let ((scene (node-scene menu-bar))
	(style (the style))
	(group (send menu-bar group))
	(window (send menu-bar window)))
    (scene-add-filled-2d-rectangle-list-primitive
     scene group nil (menu-bar-bg-color style)
     (list (+ (box-x0 menu-bar) (send window border-size))
	   (box-y0 menu-bar)
	   (- (box-x1 menu-bar) (send window border-size))
	   (box-y1 menu-bar))
     (send menu-bar object-id)
     (send menu-bar elevation))
    (when (and (plusp (frame-border-size style))
	       (> (box-y1 menu-bar) (+ (box-y window) (box-height window))))
      (scene-add-2d-line-primitive scene group nil (frame-border-size style) (border-color style)
			 (box-x0 menu-bar) (box-y1 menu-bar)
			 (box-x1 menu-bar) (box-y1 menu-bar)
			 (send menu-bar object-id)
			 (send menu-bar elevation)))))



(defmethod clim:handle-event :before ((window homemade-window-mixin) (event clim:pointer-button-press-event))
  ;;(setf (send window focused?) t)
  (focus-window window)
  (values))

(defmethod clim:handle-event :before ((self title-bar) (event clim:pointer-button-press-event))
  (unless (the window iconified?)
    (focus-window (the window)))
  (values))

(defobject popup-window-mixin (homemade-window-mixin))

(defobject homemade-window (homemade-window-mixin))

(defun make-test-window (&optional (parent (main-window clim:*default-frame-manager*))
				   (scene (krma:default-scene)))
  
  (let ((w (make-instance 'homemade-window
			  'origin (vec3 25 50 0)
			  'width 300
			  'height 200
			  'parent parent
			  'scene scene)))
    w))

