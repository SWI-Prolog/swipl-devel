/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(prolog_hooks,
          [ current_prolog_hook/1               % ?Callable
          ]).

/** <module> Known hook predicates

This library provides a table of  the   predicates  that are called as a
hook by the system or  the  libraries.  It   is  used  by  the cross
referencer to avoid reporting these predicates  as unused and by loading
data (see load_files/2 using  format(data))  to   refuse  adding clauses
to hooks.

Hooks may be added by defining prolog:hook/1.
*/

:- multifile
    prolog:hook/1.                      % +Callable

%!  prolog:hook(?Callable)
%
%   Multifile hook to declare  additional  hooks.   Callable  is  a hook
%   that is called spontaneously, e.g., from   foreign code.  Hooks that
%   can be called in any module are unqualified.

%!  current_prolog_hook(?Callable) is nondet.
%
%   True when Callable is a  known  hook.   Hooks  that  can be called in
%   any module are unqualified.  Other hooks  are qualified with the module
%   where they are called.

current_prolog_hook(Hook) :-
    prolog:hook(Hook).
current_prolog_hook(Hook) :-
    hook(Hook).

hook(attr_portray_hook(_,_)).
hook(attr_unify_hook(_,_)).
hook(attribute_goals(_,_,_)).
hook(goal_expansion(_,_)).
hook(term_expansion(_,_)).
hook(goal_expansion(_,_,_,_)).
hook(term_expansion(_,_,_,_)).
hook(resource(_,_,_)).
hook('$pred_option'(_,_,_,_)).
hook('$nowarn_autoload'(_,_)).

hook(emacs_prolog_colours:goal_classification(_,_)).
hook(emacs_prolog_colours:goal_colours(_,_)).
hook(emacs_prolog_colours:identify(_,_)).
hook(emacs_prolog_colours:style(_,_)).
hook(emacs_prolog_colours:term_colours(_,_)).
hook(pce_principal:get_implementation(_,_,_,_)).
hook(pce_principal:pce_class(_,_,_,_,_,_)).
hook(pce_principal:pce_lazy_get_method(_,_,_)).
hook(pce_principal:pce_lazy_send_method(_,_,_)).
hook(pce_principal:pce_uses_template(_,_)).
hook(pce_principal:send_implementation(_,_,_)).
hook(predicate_options:option_decl(_,_,_)).
hook(prolog:alternate_syntax(_,_,_,_)).
hook(prolog:assertion_failed(_,_)).
hook(prolog:break_hook(_,_,_,_,_,_,_)).
hook(prolog:called_by(_,_)).
hook(prolog:called_by(_,_,_,_)).
hook(prolog:comment_hook(_,_,_,_)).
hook(prolog:confirm(_,_)).
hook(prolog:console_color(_,_)).
hook(prolog:console_color(_,_,_)).
hook(prolog:debug_control_hook(_)).
hook(prolog:debug_print_hook(_,_,_)).
hook(prolog:deprecated(_,_,_)).
hook(prolog:deprecated(_,_,_,_)).
hook(prolog:doc_autolink_extension(_,_)).
hook(prolog:doc_canonical_object(_,_)).
hook(prolog:doc_category(_,_,_)).
hook(prolog:doc_compile_comment(_,_,_,_,_,_)).
hook(prolog:doc_directory(_)).
hook(prolog:doc_file_index_header(_,_,_,_)).
hook(prolog:doc_file_title(_,_,_,_,_)).
hook(prolog:doc_is_public_object(_)).
hook(prolog:doc_links(_,_,_,_)).
hook(prolog:doc_nav_tree(_,_,_,_)).
hook(prolog:doc_object(_,_,_,_,_)).
hook(prolog:doc_object_footer(_,_,_,_)).
hook(prolog:doc_object_href(_,_)).
hook(prolog:doc_object_link(_,_,_,_)).
hook(prolog:doc_object_page(_,_,_,_)).
hook(prolog:doc_object_page_footer(_,_,_,_)).
hook(prolog:doc_object_summary(_,_,_,_)).
hook(prolog:doc_object_title(_,_)).
hook(prolog:doc_page_header(_,_,_,_)).
hook(prolog:doc_places_menu(_,_,_)).
hook(prolog:doc_search_field(_,_,_)).
hook(prolog:doc_source_head(_,_,_)).
hook(prolog:doc_url_expansion(_,_,_)).
hook(prolog:doc_wiki_face(_,_,_,_)).
hook(prolog:error_message(_,_,_)).
hook(prolog:error_message(_,_,_,_)).
hook(prolog:expand_answer(_,_,_)).
hook(prolog:general_exception(_,_)).
hook(prolog:generated_predicate(_)).
hook(prolog:heartbeat).
hook(prolog:help_hook(_)).
hook(prolog:history(_,_)).
hook(prolog:hook(_)).
hook(prolog:initialize_now(_,_)).
hook(prolog:line_editor_attributes(_,_)).
hook(prolog:locate_clauses(_,_)).
hook(prolog:make_hook(_,_)).
hook(prolog:message(_,_,_)).
hook(prolog:message(_,_,_,_)).
hook(prolog:message_action(_,_)).
hook(prolog:message_context(_,_,_)).
hook(prolog:message_context(_,_,_,_)).
hook(prolog:message_line_element(_,_)).
hook(prolog:message_location(_,_,_)).
hook(prolog:message_location(_,_,_,_)).
hook(prolog:message_prefix_hook(_,_)).
hook(prolog:meta_goal(_,_)).
hook(prolog:no_autoload_module(_)).
hook(prolog:obfuscate_identifiers(_)).
hook(prolog:open_source_hook(_,_,_)).
hook(prolog:pldoc_synopsis_spec(_,_)).
hook(prolog:predicate_summary(_,_)).
hook(prolog:profile_node_label(_,_)).
hook(prolog:prolog_exception_hook(_,_,_,_,_)).
hook(prolog:prolog_tool(_,_,_,_)).
hook(prolog:qlf_dependency(_,_)).
hook(prolog:quasi_quotation_syntax(_,_)).
hook(prolog:repl_loop_hook(_,_)).
hook(prolog:residual_goals(_,_)).
hook(prolog:runtime_config(_,_)).
hook(prolog:sandbox_allowed_clause(_)).
hook(prolog:sandbox_allowed_directive(_)).
hook(prolog:sandbox_allowed_expansion(_)).
hook(prolog:sandbox_allowed_goal(_)).
hook(prolog:set_app_file_config(_)).
hook(prolog:show_profile_hook(_)).
hook(prolog:theme(_)).
hook(prolog:theme_base(_,_)).
hook(prolog:theme_hook(_)).
hook(prolog:tripwire(_,_)).
hook(prolog:url_expansion_hook(_,_,_)).
hook(prolog:version_msg(_)).
hook(prolog:xref_close_source(_,_)).
hook(prolog:xref_open_source(_,_)).
hook(prolog:xref_source_directory(_,_)).
hook(prolog:xref_source_file(_,_,_)).
hook(prolog:xref_source_identifier(_,_)).
hook(prolog:xref_source_time(_,_)).
hook(prolog:xref_update_syntax(_,_)).
hook(prolog_edit:load).
hook(prolog_edit:locate(_,_,_)).
hook(sandbox:safe_directive(_)).
hook(sandbox:safe_global_variable(_)).
hook(sandbox:safe_meta(_,_)).
hook(sandbox:safe_meta_predicate(_)).
hook(sandbox:safe_primitive(_)).
hook(sandbox:safe_prolog_flag(_,_)).
hook(shlib:unload_all_foreign_libraries).
hook(system:'$foreign_registered'(_, _)).
hook(system:predicate_option_mode(_,_)).
hook(system:predicate_option_type(_,_)).
hook(user:exception(_,_,_)).
hook(user:expand_answer(_,_)).
hook(user:expand_query(_,_,_,_)).
hook(user:file_search_path(_,_)).
hook(user:library_directory(_)).
hook(user:message_hook(_,_,_)).
hook(user:message_property(_,_)).
hook(user:portray(_)).
hook(user:prolog_clause_name(_,_)).
hook(user:prolog_file_type(_,_)).
hook(user:prolog_list_goal(_)).
hook(user:prolog_load_file(_,_)).
hook(user:prolog_predicate_name(_,_)).
hook(user:prolog_trace_interception(_,_,_,_)).
hook(user:resource(_,_)).
hook(user:thread_message_hook(_,_,_)).
hook(user:url_path(_,_)).
