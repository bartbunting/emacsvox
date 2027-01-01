;;; gmaps.el --- Google Maps  -*- lexical-binding: t; -*-

;; Copyright (c) 2006 and later, Google Inc.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: BSD-3-Clause

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Google   Maps API
;; URL: https://github.com/bartbunting/emacsvox

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions
;; are met:

;;     * Redistributions of source code must retain the above
;;       copyright notice, this list of conditions and the following
;;       disclaimer.  * Redistributions in binary form must reproduce
;;       the above copyright notice, this list of conditions and the
;;       following disclaimer in the documentation and/or other
;;       materials provided with the distribution.  * The name of the
;;       author may not be used to endorse or promote products derived
;;       from this software without specific prior written permission.

;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;; "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;; LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
;; FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
;; COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
;; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
;; HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT,
;; STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
;; ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED
;; OF THE POSSIBILITY OF SUCH DAMAGE.

;;; Commentary:
;; Implements the Google Maps API
;;; Code:

;;; Forward variable declarations:

(defvar emacsvox-user-directory)
(defvar gmaps-api-key)
(defvar gmaps-current-filter)
(defvar gmaps-current-location)
(defvar gmaps-geocoder-base)
(defvar gmaps-current-radius)
(defvar shr-inhibit-images)

;;   Required modules:

(eval-when-compile (require 'cl-lib))
(require 'g-utils)

;;;  Customizations

(defgroup gmaps nil
  "Google Maps"
  :group 'g)
;; https://developers.google.com/places/

(defcustom gmaps-api-key nil
  "Maps  API  key --- goto  https://code.google.com/apis/console to get one."
  :type '(choice
          (const :tag "None" nil)
          (string :value ""))
  :group 'gmaps)
(put 'gmaps-api-key 'emacsvox-sensitive t)

;;;  Address Structure 

(cl-defstruct gmaps--location
  address
  alias                                 ; short-form entered by user
  zip
  lat-lng)

(defvar gmaps-locations-loaded-p nil
  "Whether the locations cache has been loaded.")

(defvar gmaps-locations-file
  (expand-file-name "gmaps-locations" emacsvox-user-directory)
  "File for saved locations.")

(defsubst gmaps-locations-load ()
  "Load saved GMaps locations."
  (interactive)
  
  (when (file-exists-p gmaps-locations-file)
    (setq gmaps-locations-loaded-p (ems--fastload gmaps-locations-file))))

(defvar gmaps-location-table (make-hash-table  :test  #'equal)
  "Hash table that memoizes geolocation.")

(defun gmaps--protect-echoes (input &optional address)
  "Protect copies of marked text from INPUT in the accessible buffer.
For a geocoded ADDRESS, protect the whole address after a rewrite."
  (when (emacsvox-aural--marked-string-p input)
    (let ((mask (emacsvox-aural--mask-passwords input))
          (live (emacsvox-aural--mask-passwords input nil t))
          (case-fold-search t))
      (save-excursion
        (save-match-data
          (pcase-dolist (`(,start ,end ,props) (object-intervals mask))
            (when-let* ((kind (plist-get props 'emacsvox-aural--masked-password))
                        (words (split-string (substring-no-properties input start end))))
              (when (text-property-not-all start end 'emacsvox-aural--masked-password nil live)
                (setq kind 'concealed))
              (let ((pattern (mapconcat #'regexp-quote words "[[:space:]]+")) found)
                (goto-char (point-min))
                (while (re-search-forward pattern nil t)
                  (setq found t)
                  (put-text-property (match-beginning 0) (point)
                                     'emacsvox-aural--password-source kind))
                (when (and address (not found))
                  (put-text-property (point-min) (point-max)
                                     'emacsvox-aural--password-source kind))))))))))

(defun gmaps--protected-location (location input)
  "Protect a private copy of LOCATION using marks from INPUT."
  (let ((copy (copy-gmaps--location location)))
    (with-temp-buffer
      (insert (gmaps--location-address copy))
      (gmaps--protect-echoes input t)
      (setf (gmaps--location-address copy) (buffer-string)
            (gmaps--location-alias copy) input))
    copy))

(defun gmaps-address-location (address)
  "Look up ADDRESS without adding marked lookups to the saved locations."
  (unless gmaps-locations-loaded-p (gmaps-locations-load))
  (let ((found (gethash address gmaps-location-table))
        (marked (emacsvox-aural--marked-string-p address))
        (result nil))
    (cond
     (found (if marked (gmaps--protected-location found address) found))
     (t
      (setq result
            (let-alist (aref (gmaps-geocode address 'raw) 0)
              (make-gmaps--location
               :alias address
               :address .formatted_address
               :zip
               (g-json-get
                'short_name
                (cl-find-if ; component whose type contains postal_code
                 #'(lambda (v)
                     (cl-find
                      "postal_code" (g-json-get 'types v) :test #'string=))
                 .address_components))
               :lat-lng .geometry.location)))
      (if marked (gmaps--protected-location result address)
        (puthash address result gmaps-location-table)
        (puthash (gmaps--location-address result) result gmaps-location-table)
        (gmaps-locations-save)
        result)))))
;;;###autoload
(defun gmaps-address-geocode(address)
  "Return lat/long for a given address."
  (gmaps--location-lat-lng (gmaps-address-location address)))

(defun gmaps-address-zip(address)
  "Return ZIP code  for a given address."
  (gmaps--location-zip (gmaps-address-location address)))

(declare-function emacsvox-icon "emacsvox-sounds" (icon))

(declare-function emacsvox--save-generated-settings "emacsvox-speak" (file generate))

(defun gmaps-locations-save ()
  "Save GMaps locations unless the file has unsaved edits or changed on disk."
  (interactive)
  (require 'emacsvox-speak)
  (let ((locations gmaps-location-table))
    (when (eq t (emacsvox--save-generated-settings
                 gmaps-locations-file
                 (lambda ()
                   (insert ";;; Auto-generated. -*- lexical-binding: t; -*-\n\n"
                           "(setq gmaps-location-table\n")
                   (pp locations (current-buffer))
                   (insert ") ;;; set hash table\n\n(setq gmaps-locations-loaded-p t)\n"))))
      (when (called-interactively-p 'interactive)
        (message "Saved GMaps Locations."))
      (when (featurep 'emacsvox)
        (emacsvox-icon 'save-object)))))

;;;  Maps Geo-Coding and Reverse Geo-Coding:

;; See http://feedproxy.google.com/~r/GoogleGeoDevelopersBlog/

(defvar gmaps-geocoder-base
  "https://maps.google.com/maps/api/geocode/json?"
  "Base URL  end-point for talking to the Google Maps Geocoding service.")

(defun gmaps-geocoder-url (address)
  "Return URL   for geocoding address."
  
  (format "%saddress=%s&sensor=false&key=%s"
          gmaps-geocoder-base address
          (g--encoded-api-key gmaps-api-key)))

(defun gmaps-reverse-geocoder-url (location)
  "Return URL   for reverse geocoding location."
  (format "%slatlng=%s&sensor=false&key=%s"
          gmaps-geocoder-base location (g--encoded-api-key gmaps-api-key)))

(defun gmaps-geocode (address &optional raw-p)
  "Geocode given address.
Optional argument `raw-p' returns complete JSON  object."
  (let ((result
         (g-json-from-url (gmaps-geocoder-url (g-url-encode address)))))
    (unless (string= "OK" (g-json-get 'status result))
      (error "Error geo-coding location."))
    (cond
     (raw-p (g-json-get 'results result))
     (t (g-json-path-lookup "results.[0].geometry.location" result)))))

(defun gmaps-reverse-geocode (lat-long &optional raw-p)
  "Reverse geocode lat-long.
Optional argument `raw-p' returns raw JSON  object."
  (let ((result
         (g-json-from-url
          (gmaps-reverse-geocoder-url
           (format "%s,%s" (g-json-get 'lat lat-long) (g-json-get 'lng lat-long))))))
    (unless (string= "OK" (g-json-get 'status result))
      (error "Error reverse geo-coding."))
    (cond
     (raw-p (g-json-get 'results result))
     (t (g-json-path-lookup "results.[0].formatted_address" result)))))

(defun gmaps-postal-code-from-location (location)
  "Reverse geocode location and return postal coe."
  (condition-case nil
      (g-json-get
       'short_name
       (cl-find-if  ; component whose type contains postal_code
        #'(lambda (v)
            (cl-find "postal_code" (g-json-get 'types v) :test #'string=))
        (g-json-get ; from address_components at finest granularity
         'address_components
         (aref (gmaps-reverse-geocode location 'raw) 0))))
    (error "")))

;; Example of use:
(defvar gmaps-my-location
  nil
  "Geo coordinates --- automatically set by reverse geocoding gmaps-my-address")

(defvar gmaps-my-zip
  nil
  "Postal Code --- automatically set by reverse geocoding gmaps-my-address")

(defvar-local gmaps--using-home nil
  "Non-nil while this map follows the configured home address.")

(declare-function
 emacsvox-calendar-setup-sunrise-sunset  "emacsvox-calendar" nil)
;;;###autoload
(defcustom gmaps-my-address
  nil
  "Location address. Setting this updates gmaps-my-location
coordinates via geocoding."
  :type '(choice
          (const :tag "None" nil)
          (string  :tag "Address"))
  :set
  (lambda (sym val)
    (let ((home (and val (gmaps-address-location val))))
      (setq gmaps-my-location home
            gmaps-my-zip (and home (gmaps--location-zip home)))
      (set-default sym (and home (gmaps--location-address home)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when gmaps--using-home (setq gmaps-current-location home))))
      val))
  :group 'gweb)

;;;  Maps Directions

;; See  https://developers.google.com/maps/documentation/directions/
(defvar gmaps-directions-base
  (concat
   "https://maps.googleapis.com/maps/api/directions/json"
   "?sensor=false&origin=%s&destination=%s&mode=%s&departure_time=%d&key=")
  "Format for directions requests.  A trailing &key= takes the current API key.")

(defun gmaps-directions-url (origin destination mode)
  "Return URL   for getting directions from origin to destination.
Parameters  `origin' and  `destination' are  be url-encoded."
  
  (let ((url (format gmaps-directions-base origin destination mode (float-time))))
    (if (string-suffix-p "&key=" gmaps-directions-base)
        (concat url (g--encoded-api-key gmaps-api-key))
      url)))

;;; Places:
;; https://developers.google.com/places/documentation/
;;
(defvar gmaps-places-base
  "https://maps.googleapis.com/maps/api/place/%s/json?sensor=false&key=%s"
  "Base URL  end-point for talking to the Google Maps Places service.")

(defun gmaps-places-url-base (query-type key)
  "Return URL  for Places services.
Parameter `query-type' is one of nearbysearch or textsearch.
Parameter `key' is the API  key."
  
  (format gmaps-places-base query-type (g--encoded-api-key key)))

;;;  Google Maps API V3

;; See  https://developers.google.com/maps/documentation/directions/
(defvar gmaps-modes '("driving" "walking" "bicycling" "transit")
  "Supported modes for getting directions.")

(defun gmaps-routes (origin destination mode)
  "Return routes as found by Google Maps Directions."
  (let-alist (g-json-from-url (gmaps-directions-url origin  destination mode))
    (cond
     ((string= "OK" .status) .routes)
     (t (error "Status %s from Maps" .status)))))

;;;  Maps UI:

(make-variable-buffer-local 'gmaps-current-location)

(define-derived-mode gmaps-mode special-mode
  "Google Maps Interaction"
  "A Google Maps front-end for the Emacsvox desktop."
  (let ((start (point))
        (inhibit-read-only t))
    (setq buffer-undo-list  t)
    (goto-char (point-min))
    (insert "Google Maps Interaction")
    (put-text-property start (point) 'face 'font-lock-doc-face)
    (insert "\n\f\n")
    (setq gmaps-current-location (and gmaps-my-address (gmaps-address-location gmaps-my-address))
          gmaps--using-home t)
    (setq header-line-format
          '("Google Maps"
            (:eval (when gmaps-current-location
                     (list ": " (gmaps--location-address gmaps-current-location))))))))

(cl-declaim (special gmaps-mode-map))

(cl-loop for k in
         '(
           ("d" gmaps-driving-directions)
           ("w" gmaps-walking-directions)
           ("t" gmaps-transit-directions)
           ("b" gmaps-bicycling-directions)
           ("n" gmaps-places-nearby)
           ("c" gmaps-set-current-location)
           ("f" gmaps-set-current-filter)
           ("r" gmaps-set-current-radius)
           ("s" gmaps-places-search)
           (" " gmaps-place-details)
           ("\M-i" backward-button)
           ("\C-i" forward-button)
           ("[" backward-page)
           ("]" forward-page)
           )
         do
         (define-key  gmaps-mode-map (cl-first k) (cl-second k)))

(defvar gmaps-interaction-buffer "*Google Maps*"
  "Google Maps interaction buffer.")

(defvar-local gmaps--interaction-name nil
  "Requested name of this map when another buffer already had that name.")

;;;###autoload
(defun gmaps ()
  "Open Google Maps in its own buffer, keeping unrelated drafts intact."
  (interactive)
  (let* ((name gmaps-interaction-buffer)
         (buffer
          (cl-find-if
           (lambda (candidate)
             (with-current-buffer candidate
               (and (derived-mode-p 'gmaps-mode) (not buffer-file-name)
                    (or (equal (buffer-name) name) (equal gmaps--interaction-name name)))))
           (buffer-list))))
    (unless buffer
      (setq buffer (generate-new-buffer name))
      (with-current-buffer buffer
        (gmaps-mode)
        (setq gmaps--interaction-name name)))
    (switch-to-buffer buffer)))

(defun gmaps--use-map ()
  "Keep interactive searches and their settings in a Maps buffer."
  (unless (and (derived-mode-p 'gmaps-mode) (not buffer-file-name))
    (gmaps)))

;;;  Directions:

(defun gmaps-display-leg (leg)
  "Display a leg of a route."
  (require 'shr)
  (let ((inhibit-read-only t)
        (start (point)))
    (insert "<ol>")
    (cl-loop
     for step across (g-json-get 'steps leg) do
     (let-alist step
       (insert
        (format "<li>%s</li>\n"
                (string-join (delq nil (list .html_instructions .distance.text .duration.text))
                             " ")))))
    (insert "</ol>")
    (let ((shr-inhibit-images t))
      (shr-render-region start (point)))))

(defun gmaps-display-route (route)
  "Display route in a Maps buffer."
  (let-alist route
    (let ((i 1)
          (inhibit-read-only t)
          (length (length  .legs))
          (leg nil))
      (insert (format "Summary: %s\n" .summary))
      (cond
       ((= 1 length)
        (setq leg (aref .legs 0))
        (insert (format "From %s to %s\n%s\t%s\n"
                        (g-json-get 'start_address leg)
                        (g-json-get 'end_address leg)
                        (g-json-get 'text (g-json-get 'distance leg))
                        (g-json-get 'text (g-json-get 'duration leg))))
        (gmaps-display-leg (aref .legs 0)))
       (t
        (cl-loop
         for leg across .legs
         do
         (insert (format "Leg:%d: From %s to %s\n"
                         i
                         (g-json-get 'start_address leg)
                         (g-json-get 'end_address leg)))
         (gmaps-display-leg leg)
         (cl-incf i))))
      (when (length> .warnings 0)
        (insert "Warnings: " (if (stringp .warnings) .warnings (string-join .warnings "\n")) "\n"))
      (insert (format "Copyrights: %s\n\f\n" .copyrights)))))

(defun gmaps-read-origin-destination ()
  "Read origin and destination addresses using context-based
guesses. Addresses are returned url-encoded; if available
origin/destination may be returned as a lat,long string."
  
  (let* ((minibuffer-allow-text-properties t)
         (maps-data (get-text-property (point) 'maps-data))
         (place-location (and maps-data
                              (g-json-lookup
                               "geometry.location"
                               (get-text-property (point) 'maps-data))))
         (origin nil)
         (destination nil))
    (setq origin
          (cond
           (gmaps-current-location
            (g--encode-parts (gmaps--location-address gmaps-current-location)
                             #'url-hexify-string))
           (t (g--encode-parts (read-from-minibuffer "Start Address: ") #'url-hexify-string))))
    (setq destination
          (cond
           (place-location
            (format "%s,%s"
                    (g-json-get 'lat place-location)
                    (g-json-get 'lng place-location)))
           (t
            (g--encode-parts (read-from-minibuffer "Destination Address: ")
                             #'url-hexify-string))))
    (list origin destination)))

(defun gmaps-display-routes (routes)
  "Display routes in Maps interaction buffer."
  (let ((i 1)
        (length (length routes))
        (inhibit-read-only t))
    (cond
     ((= 1 length) (gmaps-display-route (aref routes 0)))
     (t
      (cl-loop
       for route across routes do
       (insert (format  "\nRoute %d\n" i))
       (cl-incf i)
       (gmaps-display-route route))))))

(defun gmaps-driving-directions (origin destination)
  "Driving directions from Google Maps."
  (interactive (gmaps-read-origin-destination))
  (gmaps-directions origin destination "driving"))

(defun gmaps-walking-directions (origin destination)
  "Walking directions from Google Maps."
  (interactive (gmaps-read-origin-destination))
  (gmaps-directions origin destination "walking"))

(defun gmaps-bicycling-directions (origin destination)
  "Biking directions from Google Maps."
  (interactive (gmaps-read-origin-destination))
  (gmaps-directions origin destination "bicycling"))

(defun gmaps-transit-directions (origin destination)
  "Transit directions from Google Maps."
  (interactive (gmaps-read-origin-destination))
  (gmaps-directions origin destination "transit"))

(defun gmaps-directions (origin destination mode)
  "Display  directions obtained from Google Maps."
  (interactive (append (gmaps-read-origin-destination)
                       (list (completing-read "Mode: " gmaps-modes nil t nil nil "driving"))))
  (unless (eq major-mode 'gmaps-mode)
    (error "Not in a Maps buffer."))
  (let ((inhibit-read-only t)
        (start (point-max))
        (routes (gmaps-routes origin destination mode)))
    (save-excursion
      (goto-char start)
      (atomic-change-group
        (insert (format "%s Directions\n" (capitalize mode)))
        (when routes (gmaps-display-routes routes))
        (save-restriction
          (narrow-to-region start (point-max))
          (dolist (term (list origin destination))
            (gmaps--protect-echoes (g--decode-url-value term))))))
    (goto-char start)))

;;;  Places:

;; Place Types:
;;  https://developers.google.com/places/documentation/supported_types

(defvar gmaps-place-types
  '(
    "accounting"
    "administrative_area_level_1"
    "administrative_area_level_2"
    "administrative_area_level_3"
    "airport"
    "amusement_park"
    "aquarium"
    "art_gallery"
    "atm"
    "bakery"
    "bank"
    "bar"
    "beauty_salon"
    "bicycle_store"
    "book_store"
    "bowling_alley"
    "bus_station"
    "cafe"
    "campground"
    "car_dealer"
    "car_rental"
    "car_repair"
    "car_wash"
    "casino"
    "cemetery"
    "church"
    "city_hall"
    "clothing_store"
    "colloquial_area"
    "convenience_store"
    "country"
    "courthouse"
    "dentist"
    "department_store"
    "doctor"
    "electrician"
    "electronics_store"
    "embassy"
    "fire_station"
    "floor"
    "florist"
    "funeral_home"
    "furniture_store"
    "gas_station"
    "geocode"
    "grocery_or_supermarket"
    "gym"
    "hair_care"
    "hardware_store"
    "hindu_temple"
    "home_goods_store"
    "hospital"
    "insurance_agency"
    "intersection"
    "jewelry_store"
    "laundry"
    "lawyer"
    "library"
    "liquor_store"
    "local_government_office"
    "locality"
    "locksmith"
    "lodging"
    "meal_delivery"
    "meal_takeaway"
    "mosque"
    "movie_rental"
    "movie_theater"
    "moving_company"
    "museum"
    "natural_feature"
    "neighborhood"
    "night_club"
    "painter"
    "park"
    "parking"
    "pet_store"
    "pharmacy"
    "physiotherapist"
    "plumber"
    "point_of_interest"
    "police"
    "political"
    "post_box"
    "post_office"
    "postal_code"
    "postal_code_prefix"
    "postal_town"
    "premise"
    "real_estate_agency"
    "restaurant"
    "roofing_contractor"
    "room"
    "route"
    "rv_park"
    "school"
    "shoe_store"
    "shopping_mall"
    "spa"
    "stadium"
    "storage"
    "store"
    "street_address"
    "street_number"
    "sublocality"
    "sublocality_level_1"
    "sublocality_level_2"
    "sublocality_level_3"
    "sublocality_level_4"
    "sublocality_level_5"
    "subpremise"
    "subway_station"
    "synagogue"
    "taxi_stand"
    "train_station"
    "transit_station"
    "travel_agency"
    "university"
    "veterinary_care"
    "zoo"
    )
  "List of supported Place Types.")

(defvar gmaps-current-location nil
  "Current maps location.")

(defun gmaps-set-current-location (address)
  "Set the current map's location to ADDRESS."
  (interactive
   (let ((minibuffer-allow-text-properties t))
     (unless gmaps-locations-loaded-p (gmaps-locations-load))
     (list (g--query-text (completing-read "Location: " gmaps-location-table)))))
  
  (when (called-interactively-p 'any) (gmaps--use-map))
  (setq gmaps-current-location (gmaps-address-location address)
        gmaps--using-home nil)
  (let ((emacsvox-speak-messages nil))
    (message "Moved to %s" address)))

(cl-defstruct gmaps-places-filter
  type ; singleton as per new API
  types ; multiple types (until Feb 2017)
  keyword name)

(defvar gmaps-current-filter nil
  "Currently active filter. ")
(make-variable-buffer-local 'gmaps-current-filter)

(defun gmaps-places-filter-as-params (filter)
  "Convert FILTER into URL parameters."
  (cl-flet ((field (label value)
              (when (length> value 0)
                (concat "&" label "=" (g--encode-parts value #'url-hexify-string)))))
    (concat (field "keyword" (gmaps-places-filter-keyword filter))
            (field "name" (gmaps-places-filter-name filter))
            (field "type" (gmaps-places-filter-type filter))
            (field "types" (mapconcat #'identity (gmaps-places-filter-types filter) "|")))))

(defun gmaps-places-filter-as-string (filter)
  "Convert filter structure into display-friendly string."
  (let ((keyword (gmaps-places-filter-keyword filter))
        (name (gmaps-places-filter-name filter))
        (type (gmaps-places-filter-type filter))
        (types (gmaps-places-filter-types filter)))
    (mapconcat
     #'identity
     (delq nil
           (list (when (length> keyword 0) (format "Keyword: %s" keyword))
                 (when (length> name 0) (format "Name: %s" name))
                 (when (length> type 0) (format "Type: %s" type))
                 (when types
                   (format "Types: %s" (mapconcat #'identity types "|")))))
     ", ")))

(defun gmaps--filter-description ()
  "Return the current filter description when at least one field is set."
  (when gmaps-current-filter
    (let ((text (gmaps-places-filter-as-string gmaps-current-filter)))
      (when (length> text 0) text))))

(defun gmaps-place-read-types ()
  "Returns a list of types."
  
  (let ((result nil)
        (type (completing-read "Type: Blank to quit " gmaps-place-types)))
    (while (not (= 0 (length type)))
      (cl-pushnew type result
                  :test #'string-equal)
      (setq type (completing-read "Type: Blank to quit " gmaps-place-types)))
    result))

(defun gmaps-place-read-type ()
  "Returns a type."
  
  (completing-read "Type: " gmaps-place-types))

(defun gmaps--try-nearby (filter radius)
  "Keep FILTER and RADIUS only if the nearby search succeeds."
  (prog1
      (let ((gmaps-current-filter filter)
            (gmaps-current-radius radius)
            (current-prefix-arg nil))
        (call-interactively #'gmaps-places-nearby))
    (setq gmaps-current-filter filter
          gmaps-current-radius radius)))

(defun gmaps-set-current-filter (&optional all)
  "Set up filter in current buffer.
Optional interactive prefix arg prompts for all filter fields."
  (interactive "P")
  (when (called-interactively-p 'any) (gmaps--use-map))
  (let ((minibuffer-allow-text-properties t))
    (gmaps--try-nearby
     (make-gmaps-places-filter
      :name (and all (g--query-text (read-string "Name: ")))
      :keyword (and all (g--query-text (read-string "Keyword: ")))
      :type (g--query-text (gmaps-place-read-type)))
     gmaps-current-radius)))

(defvar-local gmaps-current-radius 5000
  "Radius to use for places search.")

(defun gmaps-set-current-radius (radius)
  "Set current radius"
  (interactive "nRadius: ")
  (when (called-interactively-p 'any) (gmaps--use-map))
  (gmaps--try-nearby gmaps-current-filter radius))

(defun gmaps--show-places (url clear-filter &optional query)
  "Append the response to URL and select its first line.
QUERY is the text search, or nil for nearby places.  A successful
search with CLEAR-FILTER also clears the current filter."
  (let* ((filter (unless clear-filter gmaps-current-filter))
         (start (point-max))
         (address (unless query (gmaps--location-address gmaps-current-location)))
         (inhibit-read-only t))
    (let-alist (g-json-from-url
                (if filter (concat url (gmaps-places-filter-as-params filter)) url))
      (unless (member .status '("OK" "ZERO_RESULTS"))
        (error "Status %s from Maps" .status))
      (let* ((gmaps-current-filter filter)
             (description (gmaps--filter-description)))
        (save-excursion
          (goto-char start)
          (atomic-change-group
            (cond
             ((and (equal "OK" .status) (length> .results 0))
              (insert (if query (format "Places matching %s\n" query)
                        (format "Places within %sm of %s\n" gmaps-current-radius address)))
              (when description (insert "Filter: " description "\n"))
              (gmaps-display-places .results))
             (query (insert "No places matching " query "\n"))
             (t
              (insert (format "No places within %sm" gmaps-current-radius))
              (when description (insert " matching " description))
              (insert ".\n")))
            (save-restriction
              (narrow-to-region start (point))
              (dolist (term (list query address description))
                (when term (gmaps--protect-echoes term))))))))
    (setq gmaps-current-filter filter)
    (goto-char start)))

(defun gmaps-places-nearby (&optional clear-filter)
  "Find places near current location.
Uses default radius. optional interactive prefix arg clears any active filters."
  (interactive "P")
  (when (called-interactively-p 'any) (gmaps--use-map))
  (unless gmaps-current-location (error "Set current location."))
  (let ((coords (gmaps--location-lat-lng gmaps-current-location)))
    (gmaps--show-places
     (format "%s&location=%s,%s&radius=%s"
             (gmaps-places-url-base "nearbysearch" gmaps-api-key)
             (g-json-get 'lat coords) (g-json-get 'lng coords)
             gmaps-current-radius)
     clear-filter)))

(defun gmaps-places-search (query &optional clear-filter)
  "Perform a places search.
Use this only if you dont know the locality  of the place you're looking for.
Optional  prefix arg clears any active filters."
  (interactive
   (let ((minibuffer-allow-text-properties t))
     (list (g--query-text (read-from-minibuffer "Search For: ")) current-prefix-arg)))
  (when (called-interactively-p 'any) (gmaps--use-map))
  (gmaps--show-places
   (concat (gmaps-places-url-base "textsearch" gmaps-api-key)
           "&query=" (g--encode-parts query #'url-hexify-string))
   clear-filter query))

(defun gmaps-display-places (places)
  "Display places in Maps interaction buffer."
  (let ((length (length places))
        (inhibit-read-only t))
    (cond
     ((= 1 length) (gmaps-display-place (aref places 0)))
     (t
      (cl-loop
       for place across places do
       (gmaps-display-place place))))))

(defun gmaps-colonize-timestring (timestring)
  "Insert `:' to turn 0800 into 08:00. "
  (format "%s:%s"
          (substring timestring 0 2)
          (substring timestring 2)))

(defun gmaps-hours-for-day (hours &optional day)
  "Display hours.Day defaults to today."
  (or day (setq day  (read-number "Week Day: 0 for Sunday: ")))
  (let ((open nil)
        (close nil)
        (weekday
         (aref
          '["Sunday" "Monday" "Tuesday"
            "Wednesday" "Thursday" "Friday" "Saturday"]
          day)))
    (setq open
          (cl-find-if
           #'(lambda (h)
               (= day (g-json-lookup "open.day" h))) hours)
          close
          (cl-find-if
           #'(lambda (h) (= day (g-json-lookup "close.day" h))) hours))
    (format "%s Open: %s, Close: %s"
            weekday
            (gmaps-colonize-timestring (g-json-lookup "open.time" open))
            (gmaps-colonize-timestring (g-json-lookup "close.time" close)))))

(defun gmaps-display-places-hours (hours)
  "Display opening/closing hours."
  (let* ((inhibit-read-only t)
         (day-hours
          (gmaps-hours-for-day hours (read-number "Week Day (0 for Sunday): ")))
         (start (next-single-property-change (point) 'open-hours))
         (end (next-single-property-change start 'open-hours)))
    (delete-region start end)
    (goto-char start)
    (insert (format "%s\t" day-hours))
    (put-text-property start (point)
                       'open-hours t)))

(defun gmaps-display-place-details (details)
  "Insert place details."
  (goto-char (line-end-position))
  (insert "\n")
  (let-alist details
    (let ((start (point))
          (hours .opening_hours.periods)
          (open .opening_hours.open_now))
      (when hours
        (let ((today
               (gmaps-hours-for-day hours (read (format-time-string "%w"))))
              (here nil))
          (insert-text-button
           "[Hours]\t"
           'hours hours
           'action
           #'(lambda (b)
               (gmaps-display-places-hours  (button-get b 'hours))))
          (setq here (point))
          (insert (format "%s\t" today))
          (put-text-property  here (point) 'open-hours t)))
      (when .website
        (insert-text-button
         "[WebSite]\t"
         'url-link .website
         'action
         #'(lambda (b)
             (browse-url (button-get b 'url-link)))))
      (when .url
        (insert-text-button
         "[Places URL]\n"
         'url-link .url
         'action #'(lambda (b) (browse-url (button-get b 'url-link)))))
      (when (or .formatted_address .international_phone_number)
        (insert
         (format "%s\t%s\n" .formatted_address  .international_phone_number)))
      (insert
       (format "Open: %s\tRating: %s\tPrice: %s\n"
               (if open "Yes" "No")
               (or .ratings "N/A")
               (or .price_level "N/A")))
      (indent-rigidly start  (point) 4)
      (put-text-property start (point)
                         'place-details details)
      (goto-char start))))

(defun gmaps-display-place (place)
  "Display place in Maps buffer."
  (let-alist place
    (let ((inhibit-read-only t)
          (start (point)))
      (insert (string-join
               (delq nil (list .name
                               (if (vectorp .types) (string-join .types ", ") .types)
                               (or .vicinity .formatted_address)))
               "\t")
              "\n")
      (put-text-property start (1- (point)) 'maps-data place))))

(defun gmaps-place-details ()
  "Display details for place at point.
Insert reviews if already displaying details."
  (interactive)
  
  (unless (eq major-mode 'gmaps-mode) (error "Not in a Google Maps buffer."))
  (unless
      (or (get-text-property  (point) 'maps-data)
          (get-text-property (point) 'place-details))
    (error "No maps data at point."))
  (cond
   ((get-text-property (point) 'place-details)
    (gmaps-place-reviews))
   (t
    (let* ((inhibit-read-only t)
           (place-ref
            (g-json-get 'reference (get-text-property (point)'maps-data))))
      (unless place-ref (error "No place here"))
      (let-alist
          (g-json-from-url
           (format
            "%s&%s"
            (gmaps-places-url-base "details" gmaps-api-key)
            (format "reference=%s" place-ref)))
        (cond
         ((string= "OK" .status)
          (put-text-property (line-beginning-position) (line-end-position)
                             'place-details t)
          (gmaps-display-place-details .result))
         (t (error "Status %s from Maps" .result))))))))
(declare-function g-html-string "g-utils" (html-string))

(defun gmaps-place-reviews ()
  "Display reviews for place at point.
Place details need to have been expanded first."
  (interactive)
  (let ((inhibit-read-only t)
        (start (point))
        (details (get-text-property (point) 'place-details))
        (reviews nil))
    (unless  details (error  "No place details here."))
    (setq reviews (g-json-get 'reviews details))
    (unless reviews (error "No reviews for this place."))
    (goto-char (next-single-property-change (point)  'place-details))
    (setq start (point))
    (insert
     (with-temp-buffer
       (insert "<ol>")
       (cl-loop
        for r across reviews
        do
        (insert
         (format "<li><a href='%s'>%s %s</a> [%s] %s</li>\n"
                 (g-json-get 'author_url r)
                 (g-json-get 'author_name r)
                 (format-time-string "%m/%d/%y"
                                     (seconds-to-time (g-json-get 'time r)))
                 (g-json-get 'rating r)
                 (g-json-get 'text r))))
       (insert "</ol>")
       (g-html-string  (buffer-string))))
    (set-mark (point))
    (emacsvox-icon 'task-done)
    (goto-char start)
    (message (format "Inserted %d reviews"  (length reviews)))))

(provide 'gmaps)

;;; gmaps.el ends here
