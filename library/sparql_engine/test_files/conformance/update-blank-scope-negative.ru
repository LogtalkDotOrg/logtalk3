PREFIX : <http://example.org/>
INSERT { :s :p :o } WHERE { _:item :p ?x } ;
WITH :g INSERT { :s :p :o } USING :g WHERE { _:item :p ?x }
