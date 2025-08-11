#|
  This file is a part of Spaces
  (c) 2019 Shirakumo http://tymoon.eu (shinmera@tymoon.eu)
  Author: Yukari Hafner <shinmera@tymoon.eu>
|#

(asdf:defsystem #:spaces
  :defsystem-depends-on (:radiance)
  :class "radiance:virtual-module"
  :author "Yukari Hafner <shinmera@tymoon.eu>"
  :maintainer "Yukari Hafner <shinmera@tymoon.eu>"
  :version "0.0.0"
  :license "zlib"
  :description ""
  :homepage "https://shirakumo.org/docs/spaces/"
  :bug-tracker "https://shirakumo.org/project/spaces/issues"
  :source-control (:git "https://shirakumo.org/project/spaces.git")
  :serial T
  :components ((:file "module")
               (:file "front"))
  :depends-on ((:interface :auth)
               :pathname-utils
               :r-clip
               :i-json))
