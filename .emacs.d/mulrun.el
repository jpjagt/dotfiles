(require 'vterm)
(require 'projectile)

(defvar mulrun-project-name nil
  "Name of the project, defined in .dir-locals.el.")

(defvar mulrun-process-configs nil
  "List of process configurations, defined in .dir-locals.el.
Each element should be a plist with keys:
  :name (string) - Service name
  :rel-root-dir (string) - Relative path to root dir (default: \".\")
  :process (string) - Shell command to run.")

(defun mulrun-ensure-config ()
  "Ensure that mulrun config is loaded from .dir-locals.el."
  (interactive)
  (unless (and mulrun-project-name mulrun-process-configs)
    (message "Loading mulrun config from .dir-locals.el...")
    (hack-dir-local-variables-non-file-buffer)))

(defun mulrun-start-process (project-name service-config)
  "Start a single process defined by SERVICE-CONFIG."
  (let* ((service-name (plist-get service-config :name))
         (rel-root-dir (or (plist-get service-config :rel-root-dir) "."))
         (process-command (plist-get service-config :process))
         (project-root (projectile-project-root))
         (root-dir (expand-file-name rel-root-dir project-root))
         (buffer-name (format "*%s-%s*" project-name service-name)))
    
    ;; Create a new vterm buffer with the correct name
    (let ((buffer (get-buffer-create buffer-name)))
      (with-current-buffer buffer
        (unless (derived-mode-p 'vterm-mode)
          (vterm-mode))
        
        ;; Set the default directory for the buffer
        (setq default-directory root-dir)
        
        ;; Send the command to the vterm
        (vterm-send-string process-command)
        (vterm-send-return)
        
        ;; Display the buffer
        (display-buffer buffer)
        
        ;; Return the buffer
        buffer))))

(defun mulrun-start-all ()
  "Start all processes defined in `mulrun-process-configs'."
  (interactive)
  (mulrun-ensure-config)
  (unless (and mulrun-project-name mulrun-process-configs)
    (error "Mulrun config not properly loaded"))
  (dolist (config mulrun-process-configs)
    (mulrun-start-process mulrun-project-name config))
  (message "Started all processes for project %s" mulrun-project-name))

(defun mulrun-start-single ()
  "Start a single process chosen from a list."
  (interactive)
  (mulrun-ensure-config)
  (unless (and mulrun-project-name mulrun-process-configs)
    (error "Mulrun config not properly loaded"))
  
  (let* ((process-names (mapcar (lambda (config) (plist-get config :name)) 
                               mulrun-process-configs))
         (selected-name (completing-read "Start process: " process-names nil t))
         (selected-config (seq-find (lambda (config) 
                                     (string= (plist-get config :name) selected-name)) 
                                   mulrun-process-configs)))
    (if selected-config
        (progn
          (mulrun-start-process mulrun-project-name selected-config)
          (message "Started %s" selected-name))
      (error "Could not find process with name: %s" selected-name))))

(defun mulrun-stop-all ()
  "Kill all buffers whose name matches the pattern *PROJECT-SERVICE*."
  (interactive)
  (mulrun-ensure-config)
  (unless (and mulrun-project-name mulrun-process-configs)
    (error "Mulrun config not properly loaded"))
  
  (let ((buffer-count 0)
        (buffer-pattern (format "\\*%s-.*\\*" (regexp-quote mulrun-project-name))))
    (dolist (buffer (buffer-list))
      (when (string-match buffer-pattern (buffer-name buffer))
        (kill-buffer buffer)
        (setq buffer-count (1+ buffer-count))))
    
    (message "Stopped %d process(es) for project %s" 
             buffer-count mulrun-project-name)))

(defun mulrun-list-running ()
  "List all running mulrun processes for the current project."
  (interactive)
  (mulrun-ensure-config)
  (unless (and mulrun-project-name mulrun-process-configs)
    (error "Mulrun config not properly loaded"))
  
  (let ((buffer-pattern (format "\\*%s-.*\\*" (regexp-quote mulrun-project-name)))
        (running-buffers nil))
    
    (dolist (buffer (buffer-list))
      (when (string-match buffer-pattern (buffer-name buffer))
        (push (buffer-name buffer) running-buffers)))
    
    (if running-buffers
        (message "Running processes: %s" 
                 (mapconcat 'identity running-buffers ", "))
      (message "No running processes for project %s" mulrun-project-name))))

(when (fboundp 'defhydra)
  (defhydra mulrun-hydra (:name "Mulrun" :body-pre (mulrun-ensure-config))
    "Mulrun"
    ("a" mulrun-start-all "Start All")
    ("s" mulrun-start-single "Start Single")
    ("k" mulrun-stop-all "Stop All")
    ("l" mulrun-list-running "List Running")
    ("q" nil "Quit")))

;; Example configuration - should be in .dir-locals.el
;; ((nil . ((mulrun-project-name . "supernal-webapp")
;;          (mulrun-process-configs . ((:name "django"
;;                                      :rel-root-dir "./src/foundation"
;;                                      :process "poetry run uvicorn foundation.asgi:application --host=0.0.0.0 --port=8000 --log-level debug --reload --reload-dir ./src/foundation")
;;                                     (:name "celeryworkers"
;;                                      :rel-root-dir "./src/foundation"
;;                                      :process "poetry run celery -A -B foundation worker -l info")
;;                                     (:name "webapp"
;;                                      :rel-root-dir "./foundation-webapp"
;;                                      :process "yarn dev"))))))

(provide 'mulrun)
