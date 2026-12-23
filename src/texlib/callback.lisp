(in-package #:lisptex.texlib)

(defparameter *callback-names*
  #("find_write_file" "find_output_file" "find_image_file" "find_format_file"
    "find_read_file" "open_read_file" "find_vf_file" "read_vf_file" "find_data_file"
    "read_data_file" "find_font_file" "read_font_file" "find_map_file" "read_map_file"
    "find_enc_file" "read_enc_file" "find_type1_file" "read_type1_file"
    "find_truetype_file" "read_truetype_file" "find_opentype_file" "read_opentype_file"
    "find_cidmap_file" "read_cidmap_file" "find_pk_file" "read_pk_file" "show_error_hook"
    "process_input_buffer" "process_output_buffer" "process_jobname" "start_page_number"
    "stop_page_number" "start_run" "stop_run" "define_font" "pre_output_filter"
    "buildpage_filter" "hpack_filter" "vpack_filter" "glyph_not_found" "glyph_info"
    "hyphenate" "ligaturing" "kerning" "pre_linebreak_filter" "linebreak_filter"
    "post_linebreak_filter" "append_to_vlist_filter" "mlist_to_hlist" "finish_pdffile"
    "finish_pdfpage" "pre_dump" "start_file" "stop_file" "show_error_message"
    "show_lua_error_hook" "show_ignored_error_message" "show_warning_message"
    "hpack_quality" "vpack_quality" "process_rule" "insert_local_par" "contribute_filter"
    "call_edit" "build_page_insert" "glyph_stream_provider"
    "font_descriptor_objnum_provider" "finish_synctex" "wrapup_run" "new_graf"
    "page_order_index" "make_extensible" "process_pdf_image_content"
    "provide_charproc_data" "input_level_string")
  "callbacknames of lcallbacklib.c, in the order that numbers them from 1.")

(define-primitives callback-primitives
  ("table" () lua-callbacks)
  ("names" () *callback-names*)
  ("set" (name state)
   (let ((name (octets-string name)))
     (cond ((eql state 0) (remhash name callbacks))
           ((and (integerp state) (plusp state)) (setf (gethash name callbacks) :function))
           (t (setf (gethash name callbacks) :disabled))))
   (values)))

(defun install-callback-library (state libraries)
  (run-library state libraries "callback" (callback-primitives)))
