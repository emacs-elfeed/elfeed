;;; elfeed-db.el --- Database and model for Elfeed -*- lexical-binding: t; -*-

;; This is free and unencumbered software released into the public domain.

;; Author: Christopher Wellons <wellons@nullprogram.com>

;;; Commentary:

;; Elfeed is aware of two type of things: feeds and entries.  All dates
;; are stored as floating point epoch seconds.

;; Feeds are keyed by their user-provided feed URL, which acts as the
;; feed identity regardless of any other stated identity.  Feeds have a
;; list of entries.

;; Entries are keyed in order of preference by id (Atom), guid (RSS),
;; or link.  To avoid circular references, entries refer to their
;; parent feeds by URL.

;; Feed content is stored in a content-addressable loose-file
;; database, very similar to an unpacked Git object database.  Entries
;; have references to items in this database (`elfeed-ref'), keeping the
;; actual entry struct memory footprint small.  Most importantly, this
;; keeps the core index small so that it can quickly be written as a
;; whole to the filesystem.  The wire format is just the s-expression
;; print form of the top-level hash table.

;; The database can be compacted into a small number of compressed
;; files with the interactive function `elfeed-db-compact'.  This could
;; be used as a `kill-emacs-hook'.

;; An AVL tree containing all database entries ordered by date is
;; maintained as part of the database.  We almost always want to look
;; at entries ordered by date and this step accomplished that very
;; efficiently with the AVL tree.  This is the reasoning behind the
;; `elfeed-db-visit' interface.

;; Entry and feed objects can have arbitrary metadata attached,
;; automatically stored in the database.  The `setf'-able
;; `elfeed-meta' function is used to access these.

;;; Code:

(eval-when-compile (require 'subr-x))
(require 'avl-tree)
(require 'cl-lib)

(require 'elfeed-lib)

(defvar elfeed-feed--meta-cache (make-hash-table :test #'eq)
  "Cache of predefined feed meta data in the `elfeed-feeds' list.")

(defcustom elfeed-feeds ()
  "List of all feeds that Elfeed should follow.
You must add your feeds to this list.

In its simplest form this will be a list of strings of feed URLs.
Items in this list can also be list whose car is the feed URL and cdr
is a list of symbols to be applied to all discovered entries as
tags (\"autotags\").  Additional metadata can be specified as plist,
directly after the URL.  For example,

  (setq elfeed-feeds \\='(\"https://foo/\"
                       (\"https://bar/\" :title \"Custom Title\"
                                       blog dev)
                       (\"https://baz/\" comic fun)))

All entries from the \"baz\" feed will be tagged as \"comic\" and
\"fun\" when they are first discovered.  Entries of the \"bar\" feed
will be tagged as \"blog\" and \"dev\", and a custom title is assigned
to the feed."
  :group 'elfeed
  :type '(repeat
          (choice
           (string :tag "Feed URL")
           (cons :tag "Feed URL and autotags" string (repeat symbol))
           (cons :tag "Feed URL, metadata and autotags" string sexp)))
  :set (lambda (symbol value)
         (set-default symbol value)
         (clrhash elfeed-feed--meta-cache)))

(defgroup elfeed-db ()
  "Elfeed database."
  :group 'elfeed)

(defcustom elfeed-db-directory
  (locate-user-emacs-file "elfeed" "~/.elfeed")
  "Directory where Elfeed will store its database.
You may want to customize this setting in your user configuration.
Elfeed uses a subdirectory of your Emacs configuration by default, e.g.,
~/.config/emacs/elfeed, in order to keep the user home clean.  But if an
old ~/.elfeed directory is present, it will be used instead."
  :type 'directory)

(defcustom elfeed-db-cache-timeout 60
  "Time in seconds to keep the archive cache alive."
  :type 'natnum)

(defcustom elfeed-db-save-idle 10
  "Idle time in seconds until the database is saved.
Database saving costs time and causes a small pause in Emacs.  Therefore
defer saving if possible.  Set to nil to always save immediately."
  :type '(choice (const nil) natnum))

(defvar elfeed-db nil
  "The core database for elfeed.")

(defvar elfeed-db-feeds nil
  "Feeds hash table, part of `elfeed-db'.")

(defvar elfeed-db-entries nil
  "Entries hash table, part of `elfeed-db'.")

(defvar elfeed-db-index nil
  "Collection of all entries sorted by date, part of `elfeed-db'.")

(defconst elfeed-db-version 4
  "The database version this version of Elfeed expects to use.")

(defvar elfeed-new-entry-hook ()
  "Functions in this list are called with the new entry as its argument.
This is a chance to add custom tags to new entries.")

(defvar elfeed-db-update-hook ()
  "Functions which are called without arguments when :last-update time is updated.")

(defvar elfeed-db-unload-hook ()
  "Hook to run immediately after `elfeed-db-unload'.")

(defvar-local elfeed-db--kill-on-unload nil
  "This variable is non-nil for buffers which should be killed on unload.")

;; Data model:

(cl-defstruct (elfeed-feed (:constructor elfeed-feed--create)
                           (:copier nil))
  "A web feed, contains `elfeed-entry' structs."
  id url title author meta)

(cl-defstruct (elfeed-entry (:constructor elfeed-entry--create)
                            (:copier nil))
  "A single entry from a feed, normalized towards Atom."
  id title link date content content-type enclosures tags feed-id meta)

(defun elfeed-entry-merge (a b)
  "Merge B into A, preserving A's tags.
Return non-nil if an actual update occurred, not counting content."
  (setf (elfeed-entry-tags b) (elfeed-entry-tags a)
        (elfeed-entry-content a) (elfeed-entry-content b))
  (cl-loop for (key value) on (elfeed-entry-meta b) by #'cddr
           do (setf (elfeed-entry-meta a)
                    (plist-put (elfeed-entry-meta a) key value)))
  (not
   (zerop
    (cl-loop for i from 1 below (1- (length a))
             for part-a = (aref a i)
             for part-b = (aref b i)
             count (not (equal part-a part-b))
             do (setf (aref a i) part-b)))))

(defsubst elfeed-db-ensure ()
  "Ensure that the database has been loaded."
  (unless elfeed-db (elfeed-db-load)))

(defsubst elfeed-db-get-feed (id)
  "Get/create the feed for ID."
  (elfeed-db-ensure)
  (with-memoization (gethash id elfeed-db-feeds)
    (elfeed-feed--create :id id)))

(defsubst elfeed-db-get-entry (id)
  "Get the entry for ID."
  (elfeed-db-ensure)
  (gethash id elfeed-db-entries))

(defun elfeed-db-compare (a b)
  "Return non-nil if entry A is newer than entry B.
A and B can either be entries or ids."
  (let* ((a (if (consp a) (gethash a elfeed-db-entries) a))
         (b (if (consp b) (gethash b elfeed-db-entries) b))
         (date-a (elfeed-entry-date a))
         (date-b (elfeed-entry-date b)))
    (if (= date-a date-b)
        (string> (prin1-to-string (elfeed-entry-id a))
                 (prin1-to-string (elfeed-entry-id b)))
      (> date-a date-b))))

(defun elfeed-db-set-update-time ()
  "Update the database last-update time."
  (setf elfeed-db (plist-put elfeed-db :last-update (float-time)))
  (run-hooks 'elfeed-db-update-hook))

(defun elfeed-db-add (entries)
  "Add ENTRIES to the database."
  (elfeed-db-ensure)
  (cl-loop for entry in entries
           for id = (elfeed-entry-id entry)
           for original = (gethash id elfeed-db-entries)
           for new-date = (elfeed-entry-date entry)
           for original-date = (and original (elfeed-entry-date original))
           do (elfeed-deref-entry entry)
           when original count
           (if (= new-date original-date)
               (elfeed-entry-merge original entry)
             (avl-tree-delete elfeed-db-index id)
             (prog1 (elfeed-entry-merge original entry)
               (avl-tree-enter elfeed-db-index id)))
           into change-count
           else count
           (setf (gethash id elfeed-db-entries) entry)
           into change-count
           and do
           (progn
             (avl-tree-enter elfeed-db-index id)
             (run-hook-with-args 'elfeed-new-entry-hook entry))
           finally
           (unless (zerop change-count)
             (elfeed-db-set-update-time)))
  :success)

(defun elfeed-db-delete (entries)
  "Delete ENTRIES from database."
  (elfeed-db-ensure)
  (when entries
    (dolist (entry entries)
      (let ((id (elfeed-entry-id entry)))
        (avl-tree-delete elfeed-db-index id)
        (remhash id elfeed-db-entries)))
    (elfeed-db-set-update-time))
  :success)

(defsubst elfeed-entry-feed (entry)
  "Get the feed struct for ENTRY."
  (elfeed-db-get-feed (elfeed-entry-feed-id entry)))

(defun elfeed-normalize-tags (tags &rest more-tags)
  "Return the normalized tag list for TAGS.
Additional tag lists can be given as MORE-TAGS."
  (delete-consecutive-dups
   (sort (apply #'append tags (nconc more-tags (list ()))) #'string<)))

(define-obsolete-function-alias 'elfeed-tag-1 #'elfeed-tag "4.0.0")
(define-obsolete-function-alias 'elfeed-untag-1 #'elfeed-untag "4.0.0")

(defun elfeed-tag--apply (entry-or-entry-list hook tags fun)
  "Apply FUN to compute new tags for ENTRY-OR-ENTRY-LIST.
The HOOK is called with the list of changed entries and TAGS before the
entries are changed."
  (cl-loop for entry in (ensure-list entry-or-entry-list)
           for old = (elfeed-entry-tags entry)
           for new = (funcall fun old)
           unless (equal new old) collect entry into changed
           finally return
           (when changed
             ;; Run the hook before the changes (see #220 and #598)
             (run-hook-with-args hook changed tags)
             (cl-loop for entry in changed
                      for old = (elfeed-entry-tags entry)
                      for new = (funcall fun old)
                      do (setf (elfeed-entry-tags entry) new))
             changed)))

(defun elfeed-tag (entry-or-entry-list &rest tags)
  "Add TAGS to ENTRY-OR-ENTRY-LIST.
Run `elfeed-tag-hook' and return list of changed entries."
  (elfeed-tag--apply entry-or-entry-list 'elfeed-tag-hook tags
                     (lambda (old)
                       (elfeed-normalize-tags (append tags old)))))

(defun elfeed-untag (entry-or-entry-list &rest tags)
  "Remove TAGS from ENTRY-OR-ENTRY-LIST and run `elfeed-untag-hook'.
Run `elfeed-untag-hook' and return list of changed entries."
  (elfeed-tag--apply entry-or-entry-list 'elfeed-untag-hook tags
                     (lambda (old)
                       (cl-loop for x in old unless (memq x tags) collect x))))

(defsubst elfeed-tagged-p (tag entry)
  "Return non-nil if ENTRY is tagged by TAG."
  (memq tag (elfeed-entry-tags entry)))

(defun elfeed-db-last-update ()
  "Return the last database update time in (`float-time') seconds."
  (elfeed-db-ensure)
  (or (plist-get elfeed-db :last-update) 0))

(defmacro elfeed-db-visit (binds &rest body)
  "Visit each entry in the database from newest to oldest.
Use `elfeed-db-return' to exit early and optionally return data.
BINDS are the bindings for entry and optionally feed around BODY.

  (elfeed-db-visit (entry feed)
    (do-something entry)
    (when (some-date-criteria-p entry)
      (elfeed-db-return)))

  (elfeed-db-visit (entry)
    ...)"
  (declare (indent defun) (debug ((symbolp &optional symbolp) body)))
  `(catch 'elfeed-db-done
     (prog1 nil
       (elfeed-db-ensure)
       (avl-tree-mapc
        (lambda (id)
          (let* ((,(car binds) (elfeed-db-get-entry id))
                 ,@(and (cdr binds)
                        (string-match-p "\\`[^_]" (symbol-name (cadr binds)))
                        `((,@(cdr binds) (elfeed-entry-feed ,(car binds))))))
            ,@body))
        elfeed-db-index))))

;; I prefer if everything lives inside the elfeed-* namespace. Nevertheless keep
;; the old name for backward compatibility, since it is widely used in packages
;; depending on Elfeed.
(defalias 'with-elfeed-db-visit #'elfeed-db-visit)

(defun elfeed-feed-entries (feed-or-id)
  "Return a list of all entries for a particular feed.
The FEED-OR-ID may be a feed struct or a feed ID (url)."
  (let ((feed-id (if (elfeed-feed-p feed-or-id)
                     (elfeed-feed-id feed-or-id)
                   feed-or-id)))
    (let ((entries))
      (elfeed-db-visit (entry feed)
        (when (equal (elfeed-feed-id feed) feed-id)
          (push entry entries)))
      (nreverse entries))))

(defmacro elfeed-db-return (&optional value)
  "Use this to exit early and return VALUE from `elfeed-db-visit'."
  (declare (debug (&optional sexp)))
  `(throw 'elfeed-db-done ,value))

(defun elfeed-db-get-all-tags ()
  "Return a list of all tags currently in the database."
  (let ((table (make-hash-table :test #'eq)))
    (elfeed-db-visit (e)
      (dolist (tag (elfeed-entry-tags e))
        (setf (gethash tag table) t)))
    (sort (hash-table-keys table) #'string<)))

;; Saving and Loading:

(defvar elfeed-db--save-idle-timer nil
  "Timer to save database when idle.
See `elfeed-db-save-idle'.")

(defun elfeed-db--save-idle ()
  "Save database when Emacs is idle."
  (if elfeed-db-save-idle
      (unless elfeed-db--save-idle-timer
        (setq elfeed-db--save-idle-timer
              (run-with-idle-timer elfeed-db-save-idle nil #'elfeed-db-save)))
    (elfeed-db-save)))

(defun elfeed-db-save ()
  "Write the database index to the filesystem."
  (when elfeed-db--save-idle-timer
    (cancel-timer elfeed-db--save-idle-timer)
    (setq elfeed-db--save-idle-timer nil))
  (elfeed-db-ensure)
  (setf elfeed-db (plist-put elfeed-db :version elfeed-db-version))
  (mkdir elfeed-db-directory t)
  (let* ((coding-system-for-write 'utf-8)
         (dest (expand-file-name "index" elfeed-db-directory))
         (temp (concat dest ".tmp"))
         (write-region-inhibit-fsync nil))
    ;; We write to a temporary file and rename to avoid corrupting the database
    ;; on crash. `file-precious-flag' is insufficient as it only works for
    ;; `save-buffer'.
    (with-temp-file temp
      (let ((standard-output (current-buffer))
            (float-output-format nil)
            (print-level nil)
            (print-length nil)
            (print-circle t)) ;; No cycles, but string reuse!
        (princ (format ";;; Elfeed Database Index (version %s)\n\n"
                       elfeed-db-version))
        (prin1 elfeed-db)))
    (rename-file temp dest t)
    :success))

(defun elfeed-db--close-safely ()
  "Run GC and save without triggering any errors, for use as a safe hook."
  (ignore-errors (elfeed-db-gc))
  (ignore-errors (elfeed-db-save)))

(defun elfeed-db-save-safe ()
  "Run `elfeed-db-save' without triggering any errors, for use as a safe hook."
  (declare (obsolete #'elfeed-db--close-safely "4.0.0"))
  (ignore-errors (elfeed-db-save)))

(defun elfeed-db-gc-safe ()
  "Run `elfeed-db-gc' without triggering any errors, for use as a safe hook."
  (declare (obsolete #'elfeed-db--close-safely "4.0.0"))
  (ignore-errors (elfeed-db-gc)))

(defun elfeed-db-upgrade (_db)
  "Upgrade the database DB from a previous format."
  (declare (obsolete nil "4.0.0"))
  (error "Upgrade is not supported"))

(defun elfeed-db-load ()
  "Load the database index from the filesystem."
  (let* ((file (expand-file-name "index" elfeed-db-directory))
         (db (if (file-exists-p file)
                 (with-temp-buffer
                   (insert-file-contents file)
                   ;; May need to skip over dummy database
                   (let ((db-1 (read (current-buffer)))
                         (db-2 (ignore-errors (read (current-buffer)))))
                     (or db-2 db-1)))
               (list :version elfeed-db-version
                     :feeds (make-hash-table :test #'equal)
                     :entries (make-hash-table :test #'equal)
                     :index (avl-tree-create #'elfeed-db-compare)))))
    (unless (equal (plist-get db :version) elfeed-db-version)
      (error "Elfeed database format is outdated.  Please upgrade first using an older version of Elfeed"))
    (setf elfeed-db db
          elfeed-db-feeds (plist-get elfeed-db :feeds)
          elfeed-db-entries (plist-get elfeed-db :entries)
          elfeed-db-index (plist-get elfeed-db :index)
          ;; Internal function use required for security!
          (avl-tree--cmpfun elfeed-db-index) #'elfeed-db-compare)))

(defun elfeed-db--save-on-quit ()
  "Install hooks to save the database when quitting the current buffer."
  (setq-local elfeed-db--kill-on-unload t)
  (add-hook 'kill-buffer-hook #'elfeed-db--save-idle t 'local)
  (add-hook 'quit-window-hook #'elfeed-db--save-idle nil 'local))

(defun elfeed-db-unload ()
  "Unload the database so that it can be operated on externally.

Runs `elfeed-db-unload-hook' after unloading the database."
  (declare (completion elfeed--mode-p))
  (interactive)
  (elfeed-db-save)
  (dolist (buf (buffer-list))
    (when (buffer-local-value 'elfeed-db--kill-on-unload buf)
      (with-current-buffer buf
        ;; Make sure that `elfeed-db-save' is not executed again.
        (remove-hook 'kill-buffer-hook #'elfeed-db--save-idle 'local)
        (remove-hook 'quit-window-hook #'elfeed-db--save-idle 'local)
        (kill-buffer))))
  (setf elfeed-db nil
        elfeed-db-feeds nil
        elfeed-db-entries nil
        elfeed-db-index nil)
  (message "Database unloaded")
  (run-hooks 'elfeed-db-unload-hook))

(defun elfeed-db-size ()
  "Return a count of the number of entries in the database."
  (let ((count-table (hash-table-count elfeed-db-entries))
        (count-tree (avl-tree-size elfeed-db-index)))
    (if (= count-table count-tree)
        count-table
      (error "Elfeed database error: entry count mismatch"))))

;; Metadata:

(defsubst elfeed-meta--plist (thing)
  "Get the metadata plist for THING."
  (if (elfeed-feed-p thing)
      (elfeed-feed-meta  thing)
    (elfeed-entry-meta thing)))

(defsubst elfeed-meta--set-plist (thing plist)
  "Set the metadata plist on THING to PLIST."
  (if (elfeed-feed-p thing)
      (setf (elfeed-feed-meta thing) plist)
    (setf (elfeed-entry-meta thing) plist)))

(defsubst elfeed-db--plist-fixup (plist)
  "Remove nil values from PLIST."
  (cl-loop for (k v) on plist by #'cddr
           when v collect k and collect v))

(defun elfeed-meta (thing key &optional default)
  "Access metadata for THING (entry, feed) under KEY.
Return DEFAULT if unavailable.  During `elfeed-db-gc' and
`elfeed-db-pack', metadata values will be scanned for `elfeed-ref'
objects, such that references in metadata will be kept alive.  Note that
only list data structures will be scanned (e.g., cons, list, alist,
plist).  The data structures must not be cyclic (e.g., cyclic lists)
since the scanner is not guarded against them."
  (or (plist-get (elfeed-meta--plist thing) key)
      (when (elfeed-feed-p thing)
        (let ((plist (with-memoization (gethash thing elfeed-feed--meta-cache)
                       (let ((plist (cdr (assoc (or (elfeed-feed-url thing)
                                                    (elfeed-feed-id thing))
                                                elfeed-feeds))))
                         (or (cl-loop while (keywordp (car plist))
                                      collect (pop plist)
                                      collect (pop plist))
                             t)))))
          (and (consp plist) (plist-get plist key))))
      default))

(defun elfeed-meta--put (thing key value)
  "Set metadata to VALUE on THING under KEY."
  (unless (readablep value) (error "New value must be readable"))
  (let ((new-plist (plist-put (elfeed-meta--plist thing) key value)))
    (elfeed-meta--set-plist thing (elfeed-db--plist-fixup new-plist))
    value))

(gv-define-setter elfeed-meta (value thing key &optional _default)
  `(elfeed-meta--put ,thing ,key ,value))

(defun elfeed-meta--title (thing)
  "Return TITLE of THING."
  (or (elfeed-meta thing :title)
      (if (elfeed-feed-p thing)
          (elfeed-feed-title thing)
        (elfeed-entry-title thing))))

;; Filesystem storage:

(defvar elfeed-ref-archive nil
  "Index of archived/packed content.")

(define-obsolete-variable-alias 'elfeed-ref-cache
  'elfeed-ref--cache "4.0.0")

(defvar elfeed-ref--cache nil
  "Temporary storage of the full archive content.")

(defvar elfeed-ref--cache-timer nil
  "Cache timer to kill the buffer.")

(cl-defstruct (elfeed-ref (:constructor elfeed-ref--create)
                          (:copier nil))
  id)

(defun elfeed-ref--file (ref)
  "Determine the storage filename for REF."
  (let ((id (elfeed-ref-id ref)))
    (file-name-concat (expand-file-name "data" elfeed-db-directory)
                      (substring-no-properties id 0 2) id)))

(cl-defun elfeed-ref-archive-filename (&optional (suffix ""))
  "Return the base filename of the archive files with optional SUFFIX."
  (concat (expand-file-name "data/archive" elfeed-db-directory) suffix))

(defun elfeed-ref-archive-load ()
  "Load the archived ref index."
  (let ((archive-index (elfeed-ref-archive-filename ".index")))
    (if (file-exists-p archive-index)
        (with-temp-buffer
          (message "Loading archive...")
          (insert-file-contents archive-index)
          (setf elfeed-ref-archive (read (current-buffer))))
      (setf elfeed-ref-archive :empty))))

(defsubst elfeed-ref-archive-ensure ()
  "Ensure that the archive index is loaded."
  (unless elfeed-ref-archive (elfeed-ref-archive-load)))

(defun elfeed-ref-exists-p (ref)
  "Return non-nil if REF can be dereferenced."
  (elfeed-ref-archive-ensure)
  (or (and (hash-table-p elfeed-ref-archive)
           (not (null (gethash (elfeed-ref-id ref) elfeed-ref-archive))))
      (file-exists-p (elfeed-ref--file ref))))

(defun elfeed-deref (ref)
  "Fetch the content behind the reference REF, or nil if non-existent."
  (elfeed-ref-archive-ensure)
  (if (not (elfeed-ref-p ref))
      ref
    (let ((index (and (hash-table-p elfeed-ref-archive)
                      (gethash (elfeed-ref-id ref) elfeed-ref-archive)))
          (archive-file (elfeed-ref-archive-filename ".gz"))
          (coding-system-for-read 'utf-8))
      (if (and index (file-exists-p archive-file))
          (progn
            ;; Ensure that cache is loaded.
            (with-memoization elfeed-ref--cache (elfeed-slurp archive-file))
            ;; Clear cache after delay.
            (when elfeed-ref--cache-timer
              (cancel-timer elfeed-ref--cache-timer)
              (setq elfeed-ref--cache-timer nil))
            (setq elfeed-ref--cache-timer
                  (run-at-time elfeed-db-cache-timeout nil
                               (lambda () (setq elfeed-ref--cache nil))))
            (substring-no-properties elfeed-ref--cache (car index) (cdr index)))
        (let ((file (elfeed-ref--file ref)))
          (when (file-exists-p file)
            (elfeed-slurp file)))))))

(defun elfeed-ref (content)
  "Create a reference to CONTENT, to be persistently stored."
  (if (elfeed-ref-p content)
      content
    (let* ((id (secure-hash 'sha1 (encode-coding-string content 'utf-8 t)))
           (ref (elfeed-ref--create :id id))
           (file (elfeed-ref--file ref)))
      (prog1 ref
        (unless (elfeed-ref-exists-p ref)
          (mkdir (file-name-directory file) t)
          (let ((coding-system-for-write 'utf-8)
                ;; Content data loss is a tolerable risk.
                ;; Fsync will occur soon on index write anyway.
                (write-region-inhibit-fsync t))
            (with-temp-file file
              (insert content))))))))

(defun elfeed-deref-entry (entry)
  "Move ENTRY's content to filesystem storage and return the entry."
  (let ((content (elfeed-entry-content entry)))
    (when (stringp content)
      (setf (elfeed-entry-content entry) (and (not (string-blank-p content))
                                              (elfeed-ref content))))
    entry))

(defun elfeed-ref-delete (ref)
  "Remove the content behind REF from the database."
  (ignore-errors
    (delete-file (elfeed-ref--file ref))))

(defun elfeed-db--gc-empty-feeds ()
  "Remove feeds with no entries from the database."
  (let ((seen (make-hash-table :test #'equal)))
    (elfeed-db-visit (entry feed)
      (setf (gethash (elfeed-feed-id feed) seen) feed))
    (maphash (lambda (id _)
               (unless (gethash id seen)
                 (remhash id elfeed-db-feeds)))
             elfeed-db-feeds)))
(define-obsolete-function-alias 'elfeed-db-gc-empty-feeds
  #'elfeed-db--gc-empty-feeds "4.0.0")

(defun elfeed-db--scan-1 (cb obj)
  "Scan OBJ for `elfeed-ref' references and call CB for each reference."
  ;; Written out as a loop to scan lists efficiently since Elisp lacks TCO.
  ;; Note that cyclic objects are not supported by the database format.
  (while (cond
          ((elfeed-ref-p obj)
           (funcall cb obj)
           nil)
          ((consp obj)
           (elfeed-db--scan-1 cb (car obj))
           (setf obj (cdr obj))))))

(defun elfeed-db--scan (cb)
  "Scan database for `elfeed-ref' references and call CB for each reference."
  (let ((feeds (make-hash-table :test #'equal)))
    (elfeed-db-visit (entry)
      ;; Search for references in content, entry metadata and feed metadata
      (elfeed-db--scan-1 cb (elfeed-entry-content entry))
      (elfeed-db--scan-1 cb (elfeed-entry-meta entry))
      ;; Only scan feed metadata once. Keep track of feeds in feeds.
      (unless (gethash (elfeed-entry-feed-id entry) feeds)
        (setf (gethash (elfeed-entry-feed-id entry) feeds) t)
        (elfeed-db--scan-1 cb (elfeed-feed-meta (elfeed-entry-feed entry)))))))

(defun elfeed-db--gc-dedup-objects ()
  "Deduplicate strings and other immutable objects in the database."
  (let ((table (make-hash-table :test #'equal))
        (new-entries (make-hash-table :test #'equal)))
    ;; Load all feed ids
    (cl-loop for feed-id hash-keys of elfeed-db-feeds using (hash-value feed) do
             (progn
               (setf (gethash feed-id table) feed-id
                     (elfeed-feed-id feed) feed-id)
               (when (equal (elfeed-feed-url feed) feed-id)
                 (setf (elfeed-feed-url feed) feed-id))))
    (elfeed-db-visit (entry)
      ;; Reuse namespace id
      (when-let* ((namespace (car id)))
        (if-let* ((reused-namespace (gethash namespace table)))
            (setf (car id) reused-namespace)
          (setf (gethash namespace table) namespace)))
      ;; Reuse feed id
      (when-let* ((feed-id (elfeed-entry-feed-id entry)))
        (if-let* ((reused-feed-id (gethash feed-id table)))
            (setf (elfeed-entry-feed-id entry) reused-feed-id)
          (setf (gethash feed-id table) feed-id)))
      ;; Reuse authors
      (when-let* ((authors (elfeed-meta entry :authors)))
        (if-let* ((reused-authors (gethash authors table)))
            (setf (elfeed-meta entry :authors) reused-authors)
          (setf (gethash authors table) authors)))
      ;; Reuse entry id
      (setf (elfeed-entry-id entry) id
            (gethash id new-entries) entry))
    ;; Use new entries hash table such that ids are reused as hash table keys
    (setq elfeed-db-entries new-entries
          elfeed-db (plist-put elfeed-db :entries new-entries))))

(defun elfeed-db--gc-content-files ()
  "Clean up unused content files."
  (let* ((data (expand-file-name "data" elfeed-db-directory))
         (dirs (directory-files data t "\\`[0-9a-z]\\{2\\}\\'"))
         (ids (mapcan (lambda (d) (directory-files d nil nil t)) dirs))
         (table (make-hash-table :test #'equal)))
    (dolist (id ids)
      (setf (gethash id table) nil))
    (elfeed-db--scan
     (lambda (ref) (setf (gethash (elfeed-ref-id ref) table) t)))
    (cl-loop for id hash-keys of table using (hash-value used)
             unless (or used (member id '("." "..")))
             do (elfeed-ref-delete (elfeed-ref--create :id id))
             finally (cl-loop for dir in dirs
                              when (directory-empty-p dir)
                              do (delete-directory dir)))))

(defun elfeed-db-gc (&optional _stats)
  "Perform garbage collection on the database.
Deduplicate objects, delete empty feeds and unreferenced content files."
  (declare (advertised-calling-convention () "4.0.0"))
  (elfeed-db--gc-dedup-objects)
  (elfeed-db--gc-empty-feeds)
  (elfeed-db--gc-content-files)
  :success)

(defun elfeed-db-pack ()
  "Pack all content into a single archive for efficient storage."
  (let* ((content-dest (elfeed-ref-archive-filename ".gz"))
         (content-temp (file-name-with-extension content-dest ".tmp.gz"))
         (index-dest (elfeed-ref-archive-filename ".index"))
         (index-temp (file-name-with-extension index-dest ".tmp.index"))
         (next-archive (make-hash-table :test #'equal))
         (coding-system-for-write 'utf-8)
         (write-region-inhibit-fsync nil)
         (packed ()))
    (make-directory (expand-file-name "data" elfeed-db-directory) t)
    (with-temp-file content-temp
      (elfeed-db--scan
       (lambda (ref)
         (when-let* (((not (gethash (elfeed-ref-id ref) next-archive)))
                     (content (elfeed-deref ref)))
           (push ref packed)
           (let ((start (1- (point))))
             (insert content)
             (setf (gethash (elfeed-ref-id ref) next-archive)
                   (cons start (1- (point)))))))))
    (with-temp-file index-temp
      (let ((standard-output (current-buffer))
            (float-output-format nil)
            (print-level nil)
            (print-length nil)
            (print-circle t)) ;; No cycles, but string reuse!
        (prin1 next-archive)))
    ;; Rename two files, non-atomically! Instead use separate temporary data
    ;; directory, see https://github.com/emacs-elfeed/elfeed/pull/569.
    (rename-file content-temp content-dest t)
    (rename-file index-temp index-dest t)
    (when elfeed-ref--cache-timer
      (cancel-timer elfeed-ref--cache-timer)
      (setq elfeed-ref--cache-timer nil))
    (setq elfeed-ref--cache nil
          elfeed-ref-archive next-archive)
    (mapc #'elfeed-ref-delete packed)
    :success))

(defun elfeed-db-compact ()
  "Minimize the Elfeed database storage size on the filesystem.
This requires that `auto-compression-mode' can handle
gzip-compressed files, so the gzip program must be in your PATH."
  (declare (completion elfeed--mode-p))
  (interactive)
  (unless (elfeed-gzip-supported-p)
    (error "Aborting compaction: gzip auto-compression-mode unsupported"))
  (message "Compacting...")
  (elfeed-db-pack)
  (elfeed-db-gc)
  (message "Compacting...done"))

(unless noninteractive
  (add-hook 'kill-emacs-hook #'elfeed-db--close-safely))

(define-obsolete-function-alias 'copy-elfeed-entry
  #'copy-sequence "4.0.0")
(define-obsolete-function-alias 'copy-elfeed-feed
  #'copy-sequence "4.0.0")
(define-obsolete-function-alias 'copy-elfeed-ref
  #'copy-sequence "4.0.0")

(provide 'elfeed-db)
;;; elfeed-db.el ends here
