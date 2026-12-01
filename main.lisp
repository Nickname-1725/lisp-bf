
(deftype cell-elem () `(integer 0 255))
(deftype tape-cell/null () `(or (member no-such-cell) tape-cell))

(defstruct instr-jmp
  (nz-jump-to '() :type list)
  (z-jump-to '() :type list))
(deftype IR-instr () `(or (member > < + - in out)
                          instr-jmp))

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
                       (jump-out-stack list) 用于存储跳出循环指令的栈结构
               返回值: 指令列表
                       是否 :eof"
               (declare (type stream s))
               (case (read*)
                 (#\<
                  (multiple-value-call #'parser s (push '< instr-acc) jump-out-stack))
                 (#\>
                  (multiple-value-call #'parser s (push '> instr-acc) jump-out-stack))
                 (#\+
                  (multiple-value-call #'parser s (push '+ instr-acc) jump-out-stack))
                 (#\-
                  (multiple-value-call #'parser s (push '- instr-acc) jump-out-stack))
                 (#\.
                  (multiple-value-call #'parser s (push 'out instr-acc) jump-out-stack))
                 (#\,
                  (multiple-value-call #'parser s (push 'in instr-acc) jump-out-stack))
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
                  (when (null jump-out-stack) (error "语法错误: 过早的 `]`"))
                  (values (reverse (push (pop jump-out-stack) instr-acc)) nil))
                 (:eof ; 结束
                  (values (reverse instr-acc) t))
                 (t ; 如果遇到意外字符, 当作注释直接忽略
                  (multiple-value-call #'parser s instr-acc jump-out-stack)))))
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
       (let ((read (read-char in nil :eof)))
         (setf (data) (if (eq read :eof) 0 (char-code read))) ; 如果读到 :eof, 就存 0
         (run-IR-bf tape (cdr instr-ls) in out)))
      ((nil) ; 结束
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
  (source-stream (make-string-input-stream "") :type stream)
  (IR-instr-ls   '()                           :type list)
  (read-stream   (make-string-input-stream "") :type stream)
  (write-stream  (make-string-output-stream)   :type stream))

(defmacro with-bf (file-name &rest clauses)
  "DSL: 用来模拟加载源文件, 编译, 执行
  <完整调用> ::= ( with-bf <变量名>
                  { <命令> } + )
  <命令> ::= <加载> | <重置上下文> | <编译> | <执行>
  <加载> ::= ( load-src <加载来源> )
             <加载来源> ::= <源码字符字面量> | ( from-file <文件名> )
                         | ( from-string <源码字符字面量> )
  <重置上下文> ::= ( clear )
  <编译> ::= ( compile )
  <执行> ::= ( run [ <输入流> <输出流> ]? )
             <输入流> ::= ( input [ :standard | ( from-string <字符字面量> )] )
             <输出流> ::= ( output [ :standard | ( to-string ) ] )
"
  (macrolet ((close-stream* (file-name) ``(close (bf-env-source-stream ,,file-name)))
             (close-read* (file-name) ``(close (bf-env-read-stream ,,file-name)))
             (close-write* (file-name) ``(close (bf-env-write-stream ,,file-name))))
    `(progn
       ,@(loop for clause in clauses
               collect
               (case (car clause)
                 (load-src
                  (destructuring-bind (_ source) clause
                    (declare (ignore _))
                    (if (stringp source)
                        `(progn
                           ,(close-stream* file-name) ; 先关后开
                           (setf (bf-env-source-stream ,file-name)
                                 (make-string-input-stream ,source)))
                        (case (car source)
                          (from-file
                           (destructuring-bind (_ filename) source
                             (declare (ignore _))
                             `(progn
                                ,(close-stream* file-name) ; 先关后开
                                (setf (bf-env-source-stream ,file-name)
                                      (open ,filename :direction :input)))))
                          (from-string
                           (destructuring-bind (_ string) source
                             (declare (ignore _))
                             `(progn
                                ,(close-stream* file-name) ; 先关后开
                                (setf (bf-env-source-stream ,file-name)
                                      (make-string-input-stream ,string)))))
                          (t (error "错误: 错误的加载源文件指令"))))))
                 (clear
                  `(progn
                     ,(close-stream* file-name)
                     ,(close-read* file-name)
                     ,(close-write* file-name)
                     (setf ,file-name (make-bf-env))))
                 (compile
                  (destructuring-bind (_) clause
                    (declare (ignore _))
                    `(setf (bf-env-IR-instr-ls ,file-name)
                           (bf-parser (bf-env-source-stream ,file-name)))))
                 (run
                  (if (eq 1 (length clause))
                      `(run-IR-bf (bf-env-tape ,file-name) (bf-env-IR-instr-ls ,file-name)
                                  *standard-input* *standard-output*)
                      (destructuring-bind (_ input output) clause
                        (declare (ignore _))
                        (let ((in (case (cadr input)
                                    (:standard `*standard-input*)
                                    (t
                                     (destructuring-bind (option string) (cadr input)
                                       (case option
                                         (from-string
                                          `(progn
                                             ,(close-read* file-name) ; 先关后开
                                             (setf (bf-env-read-stream ,file-name)
                                                   (make-string-input-stream ,string))))
                                         (t (error "错误: 意外的输入流指令 ~a" option)))))))
                              (out (case (cadr output)
                                     (:standard `*standard-output*)
                                     (t
                                      (destructuring-bind (option) (cadr output)
                                        (case option
                                          (to-string
                                           `(progn
                                              ,(close-write* file-name) ; 先关后开
                                              (setf (bf-env-write-stream ,file-name)
                                                    (make-string-output-stream))))
                                          (t (error "错误: 意外地输出流指令 ~a" option))))))))
                          `(run-IR-bf (bf-env-tape ,file-name) (bf-env-IR-instr-ls ,file-name)
                                      ,in ,out)))))
                 (t (error "错误: 未知指令~a" (car clause)))))
     ,(close-stream* file-name)))) ; 关闭流

(defparameter *hello.bf* (make-bf-env))

(with-bf *hello.bf*
  (clear)
  (load-src "[这是用来打印 Hello World 的程序]++++++++
[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++.")
  (compile)
  (run (input :standard) (output :standard)))

(with-bf *hello.bf*
  (clear)
  (load-src (from-file "brainfxxk-source/hello.bf"))
  (compile)
  (run (input :standard) (output :standard)))
