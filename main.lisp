
(deftype cell-elem () `(integer 0 255))
(deftype tape-cell/null () `(or (member no-such-cell) tape-cell))

(defstruct instr-jmp
  (nz-jump-to '() :type list)
  (z-jump-to '() :type list))
(deftype IR-instr () `(or (member > < + - in out)
                          instr-jmpnz))

(defstruct tape-cell
  (elem 0 :type cell-elem)
  (next 'no-such-cell :type tape-cell/null)
  (last 'no-such-cell :type tape-cell/null))

(defmacro incf-mod-256 (place)
  `(setf ,place (mod (incf ,place) 256)))
(defmacro decf-mod-256 (place)
  `(setf ,place (mod (decf ,place) 256)))

(defmethod bf-parser ((s stream))
  (macrolet ((peek* () `(peek-char t s :eof)) ; t: 跳过所有的空白字符, 返回下一个非空白字符
             (read* () `(read-char s nil :eof)))
    (labels ((parser (s &optional (instr-acc nil) (jump-out-stack nil))
               "普通解析器
               参数:   (s stream) 读取流
                       (instr-acc list) 指令列表积累器
               返回值: 指令列表
                       是否 :eof"
               (declare (type stream s))
               (case (read*)
                 (#\<
                  (parser s (push '< instr-acc) jump-out-stack))
                 (#\>
                  (parser s (push '> instr-acc) jump-out-stack))
                 (#\+
                  (parser s (push '+ instr-acc) jump-out-stack))
                 (#\-
                  (parser s (push '- instr-acc) jump-out-stack))
                 (#\.
                  (parser s (push 'out instr-acc) jump-out-stack))
                 (#\,
                  (parser s (push 'in instr-acc) jump-out-stack))
                 (#\[
                  (let ((jump-instr (make-instr-jmp)))
                    (push jump-instr instr-acc)
                    (setf (instr-jmp-nz-jump-to jump-instr)
                          (multiple-value-bind
                                (instr-ls eof-p)
                              (parser s nil (cons jump-instr jump-out-stack))
                            (if eof-p (error "语法错误: 意外的提前结束")
                                instr-ls)))
                    (setf (instr-jmp-z-jump-to jump-instr)
                          (multiple-value-bind
                                (instr-ls eof-p)
                              (parser s nil jump-out-stack)
                            (if (and eof-p (not (null jump-out-stack)))
                                (error "语法错误: 意外的提前结束")
                                instr-ls)))
                    (values (reverse instr-acc) nil)))
                 (#\]
                  (values (reverse (push (pop jump-out-stack) instr-acc)) nil))
                 (:eof ; 结束
                  (values (reverse instr-acc) t))
                 (t ; 如果遇到意外字符, 当作注释直接忽略
                  (parser s instr-acc jump-out-stack)))))
      (parser s))))

(defmethod run-IR-bf ((tape tape-cell) (instr-ls list) (in stream) (out stream))
  "对图结构的 IR 进行执行"
  (macrolet ((instr () `(car instr-ls))
             (data  () `(tape-cell-elem tape)))
    (case (instr)
      (>
       (macrolet ((cell () `(tape-cell-next tape)))
         (when (eq 'no-such-cell (cell))
           (setf (cell) (make-tape-cell :last tape)))
         (run-IR-bf (cell) (cdr instr-ls) in out)))
      (<
       (let ((cell (tape-cell-last tape)))
         (if (eq 'no-such-cell cell)
             (error "panic: 已经到达纸带的头部! 剩余命令~a~%" instr-ls)
             (run-IR-bf cell (cdr instr-ls) in out))))
      (+ (progn
           (incf-mod-256 (data))
           (run-IR-bf tape (cdr instr-ls) in out)))
      (- (progn
           (decf-mod-256 (data))
           (run-IR-bf tape (cdr instr-ls) in out)))
      (out
       (progn
         (write-char (code-char (data)) out)
         (run-IR-bf tape (cdr instr-ls) in out)))
      (in
       (let ((read (read-char in)))
         (setf (data) (if (eq read :eof) 0 (char-code read))) ; 如果读到 :eof, 就存 0
         (run-IR-bf tape (cdr instr-ls) in out)))
      ('nil ; 结束
       nil)
      (t
       (typecase (instr)
         (instr-jmp
          (progn
            (if (eq 0 (data))
                (run-IR-bf tape (instr-jmp-z-jump-to (instr)) in out)
                (run-IR-bf tape (instr-jmp-nz-jump-to (instr)) in out))))
         (t (error "错误: 未知的指令")))))))


(defstruct bf-env
  (tape (make-tape-cell) :type tape-cell)
  (source-string (make-string-input-stream)    :type string)
  (IR-instr-ls '() :type list)
  (read-buff     (make-string-input-stream "") :type stream)
  (write-buf   f (make-string-output-stream)   :type stream))

(let ((in (make-string-input-stream "aaaaaaa"))
      (s (make-string-input-stream "[这是用来打印 Hello World 的程序]++++++++
[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++."
                                   )))
  (run-IR-bf (make-tape-cell) (bf-parser s) in *standard-output*))
