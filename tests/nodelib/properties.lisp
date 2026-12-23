(in-package :lisptex.nodelib.tests)

(defparameter *setup* '(:new :new :new :new-named :setdisc :build))

(defmacro define-step-property (name (&rest options) &body steps)
  "Random sequences of STEPS, mixed with steps that create nodes, have the same results in luatex."
  `(define-test ,name
     :parent lisptex-nodelib-suite
     (with-bench (true (check-steps (append *setup* ',steps) ,@options)))))

(define-step-property fields-agree () :scramble :setfield :setfield :getfield :index :setlink)
(define-step-property accessors-agree () :scramble :get :get :set :set :setfont :setlink)
(define-step-property list-operations-agree ()
  :insert :insert :remove :join :split :copy :flush :walk :traverse :flatten)
(define-step-property attributes-agree () :attribute :attribute :attribute :attribute-node :share :copy :flush)
(define-step-property glue-agrees () :glue :glue :effective)
(define-step-property properties-agree () :property :property :property :copy :flush)
(define-step-property current-list-agrees () :register :write-list :last-node :join)
(define-step-property whatsit-data-agrees () :user :target :action :copy :flush)
(define-step-property packing-agrees () :build :pack :pack :measure :measure :leader :leader :scramble :setfield :glue)
(define-step-property shaping-agrees () :shape :shape :shape :pack :copy :insert :remove :split)
(define-step-property interline-glue-agrees () :prevdepth)
(define-step-property skippable-nodes-agree () :skippable :scramble)
(define-step-property types-agree () :new-strange :new-named :test)
(define-step-property wrong-arguments-agree (:length 6) :junk)
(define-step-property everything-agrees (:length 60)
  :scramble :register :setfield :getfield :index :setlink :get :set :setfont :insert :remove :join :split :copy :flush
  :walk :traverse :flatten :attribute :share :glue :effective :property :write-list :last-node
  :user :target :pack :measure :leader :shape :prevdepth :skippable :test)
