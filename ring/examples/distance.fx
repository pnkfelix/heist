; By distance: graphs with no direction to them. A ring with a chord; a
; grid, and two nodes joined to nothing else; an instance of a small model
; (people, their folders, the messages in those), each kind a group; and
; that with constraints: the people in a row, over the folders.
;   fixpt run ring/examples/distance.fx     prints the four graphs' literals
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import ring edge link group by-distance same-row left-of above graph-svg (type items))
(define none (the (listof string acyclic) nil))

((with svg show!)
 (graph-svg "A ring, and a chord" none
            (list by-distance (link "a" "b") (link "b" "c") (link "c" "d") (link "d" "e") (link "e" "f") (link "f" "a") (link "a" "d"))))

((with svg show!)
 (graph-svg "A grid, and two apart" none
            (list by-distance (link "1" "2") (link "2" "3") (link "4" "5") (link "5" "6") (link "7" "8") (link "8" "9")
                  (link "1" "4") (link "4" "7") (link "2" "5") (link "5" "8") (link "3" "6") (link "6" "9") (link "x" "y"))))

(define instance items
  (list by-distance
        (edge "Alice" "Bob" "friend") (edge "Bob" "Carol" "friend") (edge "Carol" "Alice" "friend")
        (edge "Alice" "Inbox" "owns") (edge "Bob" "Drafts" "owns") (edge "Carol" "Archive" "owns")
        (edge "Inbox" "m1" "has") (edge "Inbox" "m2" "has") (edge "Drafts" "m3" "has") (edge "Archive" "m2" "has")
        (group "Person" (list "Alice" "Bob" "Carol"))
        (group "Folder" (list "Inbox" "Drafts" "Archive"))
        (group "Message" (list "m1" "m2" "m3"))))

((with svg show!) (graph-svg "An instance" none instance))
((with svg show!)
 (graph-svg "An instance, the people in a row over the folders" none
            (append instance (list (same-row "Alice" "Bob") (same-row "Bob" "Carol") (left-of "Alice" "Bob")
                                   (above "Alice" "Inbox") (above "Alice" "Drafts") (above "Alice" "Archive")))))
