:- initialization((
	tests::record_load(middle),
	(	logtalk_load(retry_child) ->
		tests::record_load(done)
	;	tests::record_load(error)
	)
)).
