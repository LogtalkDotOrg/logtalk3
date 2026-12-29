:- initialization((
	logtalk_load_context(directory, Directory),
	atom_concat(Directory, relative, Base),
	logtalk_compile(a3, [relative_to(Base), clean(on)])
)).
