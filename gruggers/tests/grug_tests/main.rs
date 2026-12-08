#![deny(warnings)]
#![allow(static_mut_refs)]
use gruggers::nt;
use gruggers::ntstring::NTStr;

mod test_bindings {
    use gruggers::CompileSettings;
    use gruggers::arena::Arena;
    use gruggers::backend::{BytecodeBackend, StubBackend};
    use gruggers::nt;
    use gruggers::ntstring::{NTOsStrPtr, NTStr, NTStrPtr};
    use gruggers::serde;
    use gruggers::state::{GrugEntityHandle, GrugInitSettings, GrugState};
    use gruggers::types::{FileId, Mode, Value};

    use std::ffi::OsStr;
    use std::path::Path;

    /// A state, the errors it last reported and the mode its files compile in.
    ///
    /// tests.c creates two states, one it runs safe and one it runs unsafe, and
    /// passes `safe_mode`, so every file this state compiles is in one mode.
    type CState = (GrugState, Arena, Mode);

    /// The decision of a state whose files all compile unsafe: grug-tests runs
    /// each test in one mode, not one mode per test directory.
    static UNSAFE_EVERY_MOD: fn(&OsStr) -> bool = |_mod_name| true;

    /// The mode of a state tests.c made, as the settings to compile its files
    /// with.
    fn compile_settings(mode: Mode) -> CompileSettings<'static> {
        match mode {
            // CompileSettings::safe() is also what a state that was asked for
            // nothing gets, so this is the path a host that grants no mod takes
            Mode::Safe => CompileSettings::safe(),
            Mode::Unsafe => CompileSettings::new(&UNSAFE_EVERY_MOD),
        }
    }

    pub extern "C" fn parse_mod_api(mod_api_path: NTOsStrPtr) -> Option<NTStrPtr<'static>> {
        let state = GrugInitSettings::new()
            .set_mod_api_path(mod_api_path.to_osstr())
            .set_mods_dir(".")
            .set_backend(StubBackend)
            .build_state();
        match state {
            Ok(_) => None,
            Err(err) => {
                let return_str: &NTStr = (&*format!("{}\0", err).leak()).try_into().unwrap();

                Some(return_str.into())
            }
        }
    }

    pub extern "C" fn create_grug_state<'a>(
        mod_api_path: NTOsStrPtr<'a>,
        mods_dir_path: NTOsStrPtr<'a>,
        safe_mode: bool,
    ) -> Option<Box<CState>> {
		// Resource reloading test picks up the 
        std::thread::sleep(std::time::Duration::from_millis(100));
        let mut state = GrugInitSettings::new()
            .set_mod_api_path(mod_api_path.to_osstr())
            .set_mods_dir(mods_dir_path.to_osstr())
            .set_poll_interval(std::time::Duration::from_millis(20))
            .set_runtime_error_handler(|error| {
                unsafe {
                    grug_tests_runtime_error_handler(
                        error.error_message,
                        error.kind as u32 as i32,
                        error.export_fn_name,
                        error.script_path,
                        error.error_string,
                    )
                };
            })
            .set_backend(BytecodeBackend::new())
            .build_state()
            .map_err(|err| {
                println!("{}", err);
                err
            })
            .ok()?;
        super::game_fn_bindings::register_game_functions(&mut state)
            .map_err(|err| {
                println!("{}", err);
                err
            })
            .ok()?;
        state
            .all_host_fns_registered()
            .map_err(|err| {
                println!("{}", err);
                err
            })
            .ok()?;
		// state.compile_all_files();
        let mode = if safe_mode { Mode::Safe } else { Mode::Unsafe };
        Some(Box::new((state, Arena::new(), mode)))
    }

    pub extern "C" fn destroy_grug_state(_state: Box<CState>) {}

    pub extern "C" fn compile_grug_file<'a>(
        cstate: &'a CState,
        path: NTOsStrPtr<'_>,
        err_out: &'_ mut Option<NTStrPtr<'a>>,
    ) -> FileId {
        let (state, arena, mode) = cstate;

        // SAFETY: Bite me
        match state.compile_grug_file(path.to_osstr(), compile_settings(*mode)) {
            Ok(id) => {
                *err_out = None;
                id
            }
            Err(err) => {
                *err_out = Some(
                    arena
                        .copy_str_into_nt(err.inner().error_string.to_str())
                        .as_ntstrptr(),
                );
                FileId::new(u64::MAX)
            }
        }
    }

    // This is actually a noop
    pub extern "C" fn destroy_grug_file(_: &CState, _file_id: FileId) {}

    pub extern "C" fn create_entity<'a>(
        (state, ..): &'a CState,
        file_id: FileId,
        err_out: &'_ mut Option<NTStrPtr<'a>>,
    ) -> Option<GrugEntityHandle<'a>> {
        unsafe { state.set_next_entity_id(42) };
        match state.create_entity(file_id) {
            Some(entity) => {
                *err_out = None;
                Some(entity)
            }
            None => {
                *err_out = Some(nt!("Some error occurred while creating entity").as_ntstrptr());
                None
            }
        }
    }

    pub extern "C" fn destroy_entity<'a>((state, ..): &'a CState, handle: GrugEntityHandle<'a>) {
        state.destroy_entity(handle);
    }

    // Holds the resource paths reported by the most recent call to
    // `update`, so that `get_updated_resources` can hand them back to
    // tests.c afterwards. Test-only plumbing, mirroring the statics tests.c
    // itself uses to capture call data.
    static mut LAST_UPDATED_RESOURCES: Option<gruggers::state::ResourcePaths> = None;

    pub extern "C" fn update<'a>(
        (state, arena, mode): &'a CState,
        err_out: &mut Option<NTStrPtr<'a>>,
    ) {
        // create_grug_state() above configures a 20ms poll interval for
        // this test binary (instead of the 1 second production default).
        // Sleeping here for comfortably longer than that guarantees at
        // least one full scan has happened since the previous call to
        // update(), instead of racing that background thread's own
        // schedule. This is test-only: real hosts call update() once per
        // frame and don't want any of this delay.
        std::thread::sleep(std::time::Duration::from_millis(100));
        let (resources, updated_files) = state.update_files(compile_settings(*mode));

		// SAFETY: single threaded test harness
		unsafe { LAST_UPDATED_RESOURCES = Some(resources) };

		for updated_file in updated_files.files() {
			if let Err(err) = updated_file.result() {
				*err_out = Some(
					arena
						.copy_str_into_nt(err.error_string.to_str())
						.as_ntstrptr(),
				);
				return;
			}
		}

        *err_out = None;
    }

    pub extern "C" fn get_updated_resources(
        _state: &CState,
        count_out: &mut usize,
    ) -> *const *const std::ffi::c_char {
        // SAFETY: single threaded test harness
        let resources = unsafe { &LAST_UPDATED_RESOURCES };
        match resources {
            Some(resources) => {
                let paths = resources.paths();
                *count_out = paths.len();
                // SAFETY: `NTBytes` is `#[repr(transparent)]` over
                // `NonNull<c_char>`, so `&[NTBytes]` has the same layout
                // as `&[*const c_char]`
                paths.as_ptr().cast::<*const std::ffi::c_char>()
            }
            None => {
                *count_out = 0;
                std::ptr::null()
            }
        }
    }

    #[allow(unused_variables)]
    pub extern "C" fn call_export_fn<'a>(
        (state, ..): &CState,
        entity: GrugEntityHandle<'a>,
        fn_name: NTStrPtr<'a>,
        args: *const Value,
        args_count: usize,
    ) {
        state.clear_error();
        unsafe { state.set_next_entity_id(42) };

        let fn_name = fn_name.to_ntstr();
        let entity_type = Path::new(
            state
                .get_script_path_rel(entity.file_id)
                .expect("input file_id is invalid"),
        )
        .file_prefix()
        .unwrap()
        .to_str()
        .unwrap()
        .split_once("-")
        .unwrap()
        .1;

        let fn_id = state.get_export_fn_id(entity_type, fn_name).unwrap();
        let args = if args_count == 0 {
            &[]
        } else {
            unsafe { std::slice::from_raw_parts(args, args_count) }
        };
        _ = state.call_export_fn(&entity, fn_id, args);
    }

    #[allow(unused_variables)]
    pub extern "C" fn dump_file_to_json<'a>(
        _state: &CState,
        input_grug_file: NTStrPtr<'a>,
        output_buffer: *mut u8,
        output_buffer_len: usize,
    ) -> i32 {
        let grug_file = input_grug_file.to_ntstr();

        match serde::dump_file_to_json(grug_file, "") {
            Ok(string) => {
                if string.len() + 1 >= output_buffer_len {
                    return 1;
                } else {
                    unsafe { string.as_ptr().copy_to(output_buffer, string.len()) };
                    unsafe { output_buffer.add(string.len()).write(b'\0') };
                }
                0
            }
            Err(err) => {
                eprintln!("{}", err);
                1
            }
        }
    }

    #[allow(unused_variables)]
    pub extern "C" fn dump_file_to_grir<'a>(
        (state, ..): &CState,
        file_path: NTOsStrPtr<'a>,
        input_grug_file: NTStrPtr<'a>,
        output_buffer: *mut u8,
        output_buffer_len: usize,
    ) -> i32 {
        match state.dump_file_to_grir(file_path.to_osstr(), input_grug_file.to_ntstr()) {
            Ok(string) => {
                if string.len() + 1 >= output_buffer_len {
                    return 1;
                } else {
                    unsafe { string.as_ptr().copy_to(output_buffer, string.len()) };
                    unsafe { output_buffer.add(string.len()).write(b'\0') };
                }
                0
            }
            Err(err) => {
                eprintln!("{}", err);
                1
            }
        }
    }

    pub extern "C" fn generate_file_from_json<'a>(
        _state: &CState,
        input_json: NTStrPtr<'a>,
        output_buffer: *mut u8,
        output_buffer_len: usize,
    ) -> i32 {
        let input_json = input_json.to_ntstr();

        match serde::generate_file_from_json(input_json) {
            Ok(string) => {
                if string.len() + 1 >= output_buffer_len {
                    return 1;
                } else {
                    unsafe { string.as_ptr().copy_to(output_buffer, string.len()) };
                    unsafe { output_buffer.add(string.len()).write(b'\0') };
                }
                0
            }
            Err(err) => {
                eprintln!("{}", err);
                1
            }
        }
    }

    pub extern "C" fn game_fn_error((state, ..): &CState, msg: NTStrPtr<'static>) {
        state.set_host_fn_error(msg.to_str());
    }

    #[allow(non_camel_case_types)]
    pub type parse_mod_api_t = for<'a> extern "C" fn(NTOsStrPtr<'a>) -> Option<NTStrPtr<'static>>;
    #[allow(non_camel_case_types)]
    pub type create_grug_state_t =
        for<'a> extern "C" fn(NTOsStrPtr<'a>, NTOsStrPtr<'a>, bool) -> Option<Box<CState>>;
    #[allow(non_camel_case_types)]
    pub type destroy_grug_state_t = extern "C" fn(Box<CState>);
    #[allow(non_camel_case_types)]
    pub type compile_grug_file_t =
        for<'a> extern "C" fn(&'a CState, NTOsStrPtr<'_>, &mut Option<NTStrPtr<'a>>) -> FileId;
    #[allow(non_camel_case_types)]
    pub type destroy_grug_file_t = extern "C" fn(&'_ CState, FileId);
    #[allow(non_camel_case_types)]
    pub type create_entity_t = for<'a> extern "C" fn(
        &'a CState,
        FileId,
        &mut Option<NTStrPtr<'a>>,
    ) -> Option<GrugEntityHandle<'a>>;
    #[allow(non_camel_case_types)]
    pub type destroy_entity_t = for<'a> extern "C" fn(&'a CState, GrugEntityHandle<'a>);
    #[allow(non_camel_case_types)]
    pub type update_t = for<'a> extern "C" fn(&'a CState, &mut Option<NTStrPtr<'a>>);
    #[allow(non_camel_case_types)]
    pub type get_updated_resources_t =
        extern "C" fn(&CState, &mut usize) -> *const *const std::ffi::c_char;
    #[allow(non_camel_case_types)]
    pub type call_export_fn_t =
        for<'a> extern "C" fn(&'a CState, GrugEntityHandle<'a>, NTStrPtr<'_>, *const Value, usize);
    #[allow(non_camel_case_types)]
    pub type dump_file_to_json_t = extern "C" fn(&CState, NTStrPtr<'_>, *mut u8, usize) -> i32;
    #[allow(non_camel_case_types)]
    pub type dump_file_to_grir_t =
        extern "C" fn(&CState, NTOsStrPtr<'_>, NTStrPtr<'_>, *mut u8, usize) -> i32;
    #[allow(non_camel_case_types)]
    pub type generate_file_from_json_t =
        extern "C" fn(&CState, NTStrPtr<'_>, *mut u8, usize) -> i32;
    #[allow(non_camel_case_types)]
    pub type game_fn_error_t = extern "C" fn(&CState, NTStrPtr<'static>);

    #[repr(C)]
    pub struct GrugStateVTable {
        parse_mod_api: parse_mod_api_t,
        create_grug_state: create_grug_state_t,
        destroy_grug_state: destroy_grug_state_t,
        compile_grug_file: compile_grug_file_t,
        destroy_grug_file: destroy_grug_file_t,
        create_entity: create_entity_t,
        destroy_entity: destroy_entity_t,
        update: update_t,
        get_updated_resources: get_updated_resources_t,
        call_export_fn: call_export_fn_t,
        dump_file_to_json: dump_file_to_json_t,
        dump_file_to_grir: dump_file_to_grir_t,
        generate_file_from_json: generate_file_from_json_t,
        game_fn_error: game_fn_error_t,
    }

    pub const STATE_VTABLE: GrugStateVTable = GrugStateVTable {
        parse_mod_api,
        create_grug_state,
        destroy_grug_state,
        compile_grug_file,
        destroy_grug_file,
        create_entity,
        destroy_entity,
        update,
        get_updated_resources,
        call_export_fn,
        dump_file_to_json,
        dump_file_to_grir,
        generate_file_from_json,
        game_fn_error,
    };

    #[repr(C)]
    pub struct GrugTestsOptions {
        pub whitelisted_test: Option<NTStrPtr<'static>>,
        pub continue_on_fail: bool,
        pub results_json_path: Option<NTStrPtr<'static>>,
    }

    #[link(name = "tests", kind = "dylib")]
    unsafe extern "C" {
        pub fn grug_tests_runtime_error_handler<'a>(
            reason: NTStrPtr<'a>,
            ty: i32,
            on_fn_name: NTStrPtr<'a>,
            on_fn_path: NTOsStrPtr<'a>,
            error_string: NTStrPtr<'a>,
        );
        #[allow(improper_ctypes)]
        pub fn grug_tests_run(
            tests_dir_path_: NTStrPtr<'static>,
            mod_api_path: NTStrPtr<'static>,
            vtable: GrugStateVTable,
            options: GrugTestsOptions,
        );
    }
}
use test_bindings::*;

mod game_fn_bindings {
    use gruggers::ast::Type;
    use gruggers::error::Error;
    use gruggers::state::GrugState;
    use gruggers::types::{HostFn, Value};
    #[link(name = "tests", kind = "dylib")]
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        safe fn game_fn_nothing<'a>                       (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_magic<'a>                         (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_d_double<'a>                      (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_initialize<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_initialize_bool<'a>               (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_identity<'a>                      (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        safe fn game_fn_max<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_say<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_show<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        safe fn game_fn_sin<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_cos<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_mega<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_eval_order_1<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_eval_order_2<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_get_false<'a>                     (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_set_is_happy<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_draw<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_assert_state_is_not_null<'a>      (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_blocked_alrm<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_spawn<'a>                         (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_spawn_d<'a>                       (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_has_resource<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_has_optional_resource<'a>         (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_has_entity<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_has_string<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_get_opponent<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_set_d<'a>                         (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_get_os<'a>                        (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_set_opponent<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_motherload<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_motherload_subless<'a>            (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_offset_32_bit_f32<'a>             (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_offset_32_bit_i32<'a>             (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_offset_32_bit_string<'a>          (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_talk<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_get_position<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_set_position<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_cause_game_fn_error<'a>           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_call_on_b_fn<'a>                  (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_call_on_b_fn_number<'a>           (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_box_number<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_print_csv<'a>                     (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_vec_number_new<'a>                (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_vec_number_push<'a>               (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_vec_number_pop<'a>                (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_vec_number_insert<'a>             (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_vec_number_with_capacity<'a>      (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_utils<'a>                         (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_Utils_assert_state_is_not_null<'a>(state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_Utils_cause_game_fn_error<'a>     (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;
        safe fn game_fn_Utils_call_on_b_fn<'a>            (state: &'a GrugState, values: *const Value, generics: &[Type; 0]) -> Value;

        #[expect(clashing_extern_declarations)]
        #[link_name = "game_fn_vec_number_new"]
        safe fn game_fn_vec_new<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        #[expect(clashing_extern_declarations)]
        #[link_name = "game_fn_vec_number_push"]
        safe fn game_fn_vec_push<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value; 
		#[expect(clashing_extern_declarations)] 
		#[link_name = "game_fn_vec_number_pop"]
        safe fn game_fn_vec_pop<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        #[expect(clashing_extern_declarations)]
        #[link_name = "game_fn_vec_number_insert"]
        safe fn game_fn_vec_insert<'a>                        (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;

        safe fn game_fn_box<'a>                               (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        safe fn game_fn_box_get<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;

        safe fn game_fn_default<'a>                           (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        safe fn reg_game_fn_default                           (generics: &[Type<'static>; 1]) -> Option<HostFn<1, GrugState>>;
        safe fn reg_game_fn_specialized                       (generics: &[Type<'static>; 2]) -> Option<HostFn<2, GrugState>>;

        safe fn game_fn_dict<'a>                              (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
        safe fn game_fn_dict_from_vec<'a>                     (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
        safe fn game_fn_dict_put<'a>                          (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;

        #[expect(clashing_extern_declarations)]
        #[link_name = "game_fn_cause_game_fn_error"]
        safe fn game_fn_cause_game_fn_error_generic<'a>       (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;
        #[expect(clashing_extern_declarations)]
        #[link_name = "game_fn_Utils_cause_game_fn_error"]
        safe fn game_fn_Utils_cause_game_fn_error_generic<'a> (state: &'a GrugState, values: *const Value, generics: &[Type; 1]) -> Value;

        safe fn game_fn_make_pair<'a>                         (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
        safe fn game_fn_count_matching<'a>                    (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
        safe fn game_fn_pair_first<'a>                        (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
        safe fn game_fn_pair_second<'a>                       (state: &'a GrugState, values: *const Value, generics: &[Type; 2]) -> Value;
    }
    pub fn register_game_functions(state: &mut GrugState) -> Result<(), Error> {
        unsafe {
            state.register_host_fn("nothing"                 , game_fn_nothing                 )?;
            state.register_host_fn("magic"                   , game_fn_magic                   )?;
            state.register_host_fn("initialize"              , game_fn_initialize              )?;
            state.register_host_fn("initialize_bool"         , game_fn_initialize_bool         )?;
            state.register_host_fn("identity"                , game_fn_identity                )?;
            state.register_host_fn("max"                     , game_fn_max                     )?;
            state.register_host_fn("say"                     , game_fn_say                     )?;
            state.register_host_fn("show"                    , game_fn_show                    )?;
            state.register_host_fn("sin"                     , game_fn_sin                     )?;
            state.register_host_fn("cos"                     , game_fn_cos                     )?;
            state.register_host_fn("mega"                    , game_fn_mega                    )?;
            state.register_host_fn("eval_order_1"            , game_fn_eval_order_1            )?;
            state.register_host_fn("eval_order_2"            , game_fn_eval_order_2            )?;
            state.register_host_fn("get_false"               , game_fn_get_false               )?;
            state.register_host_fn("set_is_happy"            , game_fn_set_is_happy            )?;
            state.register_host_fn("draw"                    , game_fn_draw                    )?;
            state.register_host_fn("assert_state_is_not_null", game_fn_assert_state_is_not_null)?;
            state.register_host_fn("blocked_alrm"            , game_fn_blocked_alrm            )?;
            state.register_host_fn("spawn"                   , game_fn_spawn                   )?;
            state.register_host_fn("spawn_d"                 , game_fn_spawn_d                 )?;
            state.register_host_fn("has_resource"            , game_fn_has_resource            )?;
            state.register_host_fn("has_optional_resource"   , game_fn_has_optional_resource   )?;
            state.register_host_fn("has_entity"              , game_fn_has_entity              )?;
            state.register_host_fn("has_string"              , game_fn_has_string              )?;
            state.register_host_fn("get_opponent"            , game_fn_get_opponent            )?;
            state.register_host_fn("set_d"                   , game_fn_set_d                   )?;
            state.register_host_fn("get_os"                  , game_fn_get_os                  )?;
            state.register_host_fn("set_opponent"            , game_fn_set_opponent            )?;
            state.register_host_fn("motherload"              , game_fn_motherload              )?;
            state.register_host_fn("motherload_subless"      , game_fn_motherload_subless      )?;
            state.register_host_fn("offset_32_bit_f32"       , game_fn_offset_32_bit_f32       )?;
            state.register_host_fn("offset_32_bit_i32"       , game_fn_offset_32_bit_i32       )?;
            state.register_host_fn("offset_32_bit_string"    , game_fn_offset_32_bit_string    )?;
            state.register_host_fn("talk"                    , game_fn_talk                    )?;
            state.register_host_fn("get_position"            , game_fn_get_position            )?;
            state.register_host_fn("set_position"            , game_fn_set_position            )?;
            state.register_host_fn("cause_game_fn_error"     , game_fn_cause_game_fn_error     )?;
            state.register_host_fn("call_on_b_fn"            , game_fn_call_on_b_fn            )?;
            state.register_host_fn("call_on_b_fn_number"     , game_fn_call_on_b_fn_number     )?;
            state.register_host_fn("box_number"              , game_fn_box_number              )?;
            state.register_host_fn("print_csv"               , game_fn_print_csv               )?;
            state.register_host_fn("vec_number_new"          , game_fn_vec_number_new          )?;
            state.register_host_fn("utils"                   , game_fn_utils                   )?;

            state.register_method ("VecNumber", "push", game_fn_vec_number_push                  )?;
            state.register_method ("VecNumber", "pop", game_fn_vec_number_pop                    )?;
            state.register_method ("VecNumber", "insert", game_fn_vec_number_insert              )?;
			
            // Static methods. These reuse the same native functions as their free-function counterparts.
            state.register_method ("VecNumber", "new", game_fn_vec_number_new                    )?;
            state.register_method ("VecNumber", "with_capacity", game_fn_vec_number_with_capacity)?;
            state.register_method ("D"        , "magic", game_fn_magic                           )?;
            state.register_method ("D"        , "double", game_fn_d_double                       )?;
            state.register_method ("Utils"    , "fail", game_fn_cause_game_fn_error              )?;

            state.register_method ("Utils", "assert_state_is_not_null", game_fn_Utils_assert_state_is_not_null,      )?;
            state.register_method ("Utils", "cause_game_fn_error", game_fn_Utils_cause_game_fn_error,                )?;
            state.register_method ("Utils", "call_on_b_fn", game_fn_Utils_call_on_b_fn                               )?;
            state.register_method ("Utils", "cause_game_fn_error_generic", game_fn_Utils_cause_game_fn_error_generic,)?;

            state.register_host_fn("vec", game_fn_vec_new                    )?;
            state.register_method ("Vec", "push", game_fn_vec_push           )?;
            state.register_method ("Vec", "pop", game_fn_vec_pop             )?;
            state.register_method ("Vec", "insert", game_fn_vec_insert       )?;
            // Static method. reusing the same native symbol as the free "vec" function.
            state.register_method ("Vec", "new", game_fn_vec_new             )?;

            state.register_host_fn("box", game_fn_box                        )?;
            state.register_method ("Box", "get", game_fn_box_get             )?;

            state.register_host_fn("make_pair", game_fn_make_pair            )?;
            state.register_host_fn("count_matching", game_fn_count_matching  )?;
            state.register_method ("Pair"     , "first" , game_fn_pair_first )?;
            state.register_method ("Pair"     , "second", game_fn_pair_second)?;

            state.register_host_fn("dict"         , game_fn_dict             )?;
            state.register_host_fn("dict_from_vec", game_fn_dict_from_vec    )?;
            state.register_method ("Dict"         , "put", game_fn_dict_put  )?;

            state.register_host_fn("default"                    , game_fn_default                    )?;
            state.register_reg_fn ("default"                    , reg_game_fn_default                )?;
            state.register_reg_fn ("specialized"                , reg_game_fn_specialized            )?;
            state.register_host_fn("cause_game_fn_error_generic", game_fn_cause_game_fn_error_generic)?;

            Ok(())
        }
    }
}
use std::io::Write;

pub fn main() {
    let mut args = std::env::args().collect::<Vec<_>>();

    // args[0] is the executable path.
    // Only treat args[1] as the whitelisted test name if it isn't itself a
    // flag; otherwise leave it in `args` so the loop below can pick it up.
    let mut whitelisted_test = None;
    if args.len() >= 3 && !args[2].starts_with("--") {
        let mut test = args.remove(2);
        test.push('\0');
        whitelisted_test =
            unsafe { Some(NTStr::from_str_unchecked(String::leak(test)).as_ntstrptr()) };
    }

    let mut continue_on_fail = false;
    let mut results_json_path = None;
    let mut i = 2;
    while i < args.len() {
        if args[i] == "--continue-on-fail" {
            args.remove(i);
            continue_on_fail = true;
        } else if args[i] == "--results-json-path" {
            args.remove(i);
            if i < args.len() {
                let mut path = args.remove(i);
                path.push('\0');
                results_json_path =
                    unsafe { Some(NTStr::from_str_unchecked(String::leak(path)).as_ntstrptr()) };
            }
        } else {
            i += 1;
        }
    }

    let grug_tests_path = nt!("src/grug-tests/tests");
    let mod_api_path = nt!("src/grug-tests/mod_api.json");

    std::panic::set_hook(Box::new(|info| {
        _ = std::io::stdout().write_fmt(format_args!(
            "{}: {}\n",
            info.location().unwrap(),
            info.payload_as_str().unwrap_or("No info")
        ));
        std::process::exit(2);
    }));
    unsafe {
        grug_tests_run(
            grug_tests_path.as_ntstrptr(),
            mod_api_path.as_ntstrptr(),
            STATE_VTABLE,
            GrugTestsOptions {
                whitelisted_test,
                continue_on_fail,
                results_json_path,
            },
        )
    }
    _ = std::panic::take_hook();
}
