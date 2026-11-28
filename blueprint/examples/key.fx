; A key typed in the editor's web page, as a message sequence chart.
;   fixpt run blueprint/examples/key.fx     prints the chart's literal
(define svg (load-module "../svg.fx"))
(define seq (load-module "../sequence.fx"))
(import-with-syntax seq)
((with svg show!)
 (sequence-chart "A key, typed in the page"
   ((page "page") (relay "relay.py") (ed "editor"))
   (message page relay "k 61")
   (message relay ed "D 3 6b203631")
   (note ed "the frame's turn")
   (message ed ed "lay out, paint")
   (reply ed relay "D 3 {screen}")
   (reply relay page "screen")
   (divider "nothing more to do")
   (signal ed page "settled")))
