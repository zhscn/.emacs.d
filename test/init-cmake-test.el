;;; init-cmake-test.el --- CMake indentation tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'init-cmake)

(defun my-cmake-test--indent (expected)
  "Check that indentation restores EXPECTED and remains stable on a second pass."
  (with-temp-buffer
    (cmake-mode)
    (setq-local indent-tabs-mode nil)
    (insert (replace-regexp-in-string "^ +" "" expected))
    (dotimes (_ 2)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) expected)))))

(ert-deftest my-cmake-source-groups ()
  (my-cmake-test--indent
   "if(ENABLE_MODULES)
  target_sources(
    hachimi
    PUBLIC
      FILE_SET modules
        TYPE CXX_MODULES
        BASE_DIRS
          src
          generated
        # Module interfaces
        FILES
          src/foo.ccm
          generated/bar.ccm
      FILE_SET HEADERS
        FILES
          include/foo.h
    # Implementation
    PRIVATE
      main.cc
      foo.cc
    INTERFACE
      api.h
    PRIVATE
      extra.cc
  )
endif()
"))

(ert-deftest my-cmake-source-argument-roles ()
  (my-cmake-test--indent
   "target_sources(
  FILES
  PRIVATE
    TYPE
    BASE_DIRS
    FILES
    FILE_SET
    main.cc
  PUBLIC
    FILE_SET HEADERS
      FILES
        include/foo.h
  PRIVATE
    FILES
    bar.cc
)
"))

(ert-deftest my-cmake-source-literals ()
  (my-cmake-test--indent
   "TARGET_SOURCES (app
  PRIVATE
    \"$<$<CONFIG:Debug>:${CMAKE_CURRENT_SOURCE_DIR}/dbg.cpp>\"
    \"file PRIVATE name.cc\"
    [=[foo FILE_SET HEADERS]=]
    #[[ PUBLIC FILE_SET HEADERS ]]
    ${FILES}
    foo\\ PUBLIC
    source.cc
  \"PUBLIC\"
    [[FILE_SET]] api
      TYPE HEADERS
      FILES
        include/thing.h
)
"))

(ert-deftest my-cmake-source-wrapped-arguments ()
  (my-cmake-test--indent
   "target_sources(app
  PUBLIC
    FILE_SET api TYPE HEADERS
      BASE_DIRS include
                generated
      FILES include/foo.h
            generated/bar.h

  PRIVATE main.cc
          other.cc)
message(done)
"))

(ert-deftest my-cmake-source-edit-prefix ()
  (with-temp-buffer
    (cmake-mode)
    (insert "target_sources(t\n  PUBLIC\n    FILE_SET HEADERS\n      FILES\na.h")
    (indent-according-to-mode)
    (should (= (current-indentation) 8))
    (save-excursion
      (search-backward "FILE_SET HEADERS")
      (replace-match "foo.cc"))
    (indent-according-to-mode)
    (should (= (current-indentation) 4))))

(ert-deftest my-cmake-source-typing ()
  (with-temp-buffer
    (cmake-mode)
    (setq-local indent-tabs-mode nil)
    (let ((electric-indent-mode t))
      (insert "target_sources(t\n  PRIVATE\n    a.cc\n    PUBLIC")
      (let ((last-command-event ?\s)) (self-insert-command 1))
      (should (= (current-indentation) 2))
      (insert "FILE_SET headers")
      (newline nil t)
      (should (= (current-column) 6))
      (insert "TYPE")
      (newline nil t)
      (should (= (current-column) 8))
      (insert "HEADERS")
      (newline nil t)
      (should (= (current-column) 6))
      (insert "FILES")
      (newline nil t)
      (should (= (current-column) 8))
      (insert "foo.h")
      (newline nil t)
      (let ((last-command-event ?\))) (self-insert-command 1))
      (should (zerop (current-indentation))))))

;;; init-cmake-test.el ends here
