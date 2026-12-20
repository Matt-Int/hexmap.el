;; hexmap.el --- An EIEIO implementation for representing hexes. -*- lexical-binding: t -*-
;; Author: Mattias <mattias1126@protonmail.com>
;; Maintainer: Mattias <mattias1126@protonmail.com>
;; Keywords: hexes mapping ttrpg
;; Version 0.1.0
;; URL: <todo: include url>
;; Package-Requires: ((emacs "29.0.50") (svg "1.1"))

;;; Commentary:

;;; Code:

(defclass hexmap-coordinates ()
  ((q :initarg :q
      :initform 0
      :type integer
      :documentation "The Q coordinate for the hex.")
   (r :initarg :r
      :initform 0
      :type integer
      :documentation "The R coordinate for the hex."))
  :documentation "Axial coordinate for a hex.")

(defclass hexmap-path ()
  ((start :initarg :start
	  :initform 0
	  :type integer
	  :documentation "The start of the path within a hex.")
   (end :initarg :end
	:type integer
	:initform 3
	:documentation "The end of the path within a hex.")
   (variant :initarg :variant
	    :type symbol
	    :initform 'road
	    :documentation "The type of path this is, e.g. Road or River.")))

(defclass hexmap-feature ()
  ((type :initarg :type
	 :type symbol
	 :documentation "What kind of feature this is.")
   (label :initarg :label
	  :type string
	  :documentation "If a label should be applied to the feature on the map.")))

(defclass hexmap-hex ()
  ((coordinates :initarg :coords
		:initform (make-instance hexmap-coordinates :q 0 :r 0)
		:type hexmap-coordinates)
   (biome :initarg :biome
	  :type symbol
	  :documentation "The type of biome represented in the hex.")
   (terrain :initarg :terrain
	    :type symbol
	    :documentation "The terrain to draw in the hex")
   (features :initarg :features
	     :type list
	     :documentation "List of features within the hex.")
   (paths :initarg :paths
	  :type list
	  :documentation "List of roads and rivers as `hexmap-path' instances")))

(hexmap-hex :features '(list (hexmap-feature :label "whoop") (hexmap-feature :label "nope")))

(provide 'hexmap)
;;; hexmap.el ends here
