#pragma once

#ifdef __cplusplus
extern "C" {
#endif

#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>

typedef uint64_t grug_id;

typedef grug_id grug_export_fn_id;
#define INVALID_GRUG_ON_FN_ID UINT64_MAX

typedef grug_id grug_file_id;
#define INVALID_GRUG_FILE_ID UINT64_MAX

typedef grug_id grug_entity_id;
#define INVALID_GRUG_ENTITY_ID UINT64_MAX

typedef grug_id grug_object_id;
#define INVALID_GRUG_OBJECT_ID UINT64_MAX

// Doesn't matter what fields are there as long as the size doesn't change
union grug_value {
	double _number;
	bool _bool;
	// Null terminated, this doesn't use the grug_string type because benchmarks showed adding the extra 8 bytes per value halved argument passing performance even for non-string types.
	char const* _string;
	grug_object_id _id;
};

struct grug_state;

// Information about an entity. 
// These fields should be treated as readonly by the game
// Backends can modify `data` when initialing or deinitializing data
struct grug_entity {
	grug_entity_id id;
	grug_file_id file_id;
	void* data;
};

// A handle to an entity refers to the storage location of a grug_entity.
// These may be reused if an entity is destroyed.
//
// The id field within the entity is unique per entity and will not be reused even after an entity is destroyed
//
// This may either be just an integer or a pointer to the actual storage
typedef struct grug_entity* grug_entity_handle;

// Indicates a location within an (implicit) source file
struct grug_source_span {
	size_t offset;
	size_t line;
};

struct grug_type;

// The resolved generics of a call are the third argument. A host function
// cannot leave them out: the library always passes them, and generic host
// functions (Option, List, and so on) dispatch on them.
typedef union grug_value (*host_fn)(struct grug_state* gst, const union grug_value[], const struct grug_type* generics);

// A registration function resolves the generics once and returns the host
// function to call for them. Implementations may cache the result, so these
// have to be pure. Returning NULL falls back to the host function registered
// with grug_register_host_fn for the same function, and is a compile error if
// there is none.
typedef host_fn (*reg_fn)(const struct grug_type* generics);

typedef struct {
	uint8_t tag[4];
} grug_error_kind;

// More specific constants are in error.rs in gruggers core, move them over if they are needed
#define grug_error_kind_none    ((struct grug_error_kind) {{0x0, 0x0, 0x0, 0x0}})
#define grug_error_kind_init    ((struct grug_error_kind) {{0x1, 0x0, 0x0, 0x0}})
#define grug_error_kind_compile ((struct grug_error_kind) {{0x2, 0x0, 0x0, 0x0}})
#define grug_error_kind_runtime ((struct grug_error_kind) {{0x3, 0x0, 0x0, 0x0}})

static inline bool grug_error_kind_matches(grug_error_kind left, grug_error_kind right) {
	size_t i = 0; 
	while (i < sizeof(grug_error_kind) / sizeof(uint8_t)) {
		if left.tag[i] == 0 || right.tag[i] == 0 {
			return true;
		} else if left.tag[i] != right.tag[i] {
			return false;
		}
		i += 1;
	}
	return true;
}

enum grug_runtime_error_kind {
	GRUG_RUNTIME_ERROR_STACK_OVERFLOW,
	GRUG_RUNTIME_ERROR_TIME_LIMIT_EXCEEDED,
	GRUG_RUNTIME_ERROR_HOST_FN,
};

struct grug_stack_frame {
    /// The name of the function being executed
	char* fn_name;
    /// The path to the file relative to the mods directory
    ///
    /// file_path == NULL (None in c) indicates that this is a host fn frame.
    /// if file_path is none, the span and file text is the span within the last grug script.
	char* file_path;
    /// The location in code where another function was called
	grug_source_span span;
    /// The entire text of the file where the frame occurred
	char* file_text;
};

struct grug_runtime_error {
    // The kind of runtime error
	uint32_t error_kind;
    /// The state of the callstack when the error occurred
    /// This is a best effort guess at the state which may or may not be
    /// deformed due to optimizations
	struct {
		struct grug_stack_frame* frames;
		size_t len;
	} call_stack;
    /// The last export function that was called before the error occurred
	char* export_fn_name;
    /// The script path of the last export function that was called.
    /// Must be valid to convert to an OsStr.
	char* script_path;
    /// The location the error occurred at
	grug_source_span err_span;
    /// The source line where the error occurred.
	/// There might be a null byte inside the string, so this contains a length
	struct {
		char* ptr;
		size_t len;
	} source_line;
    /// A message string that explains the error
	char* error_message;
    /// A string that can be directly printed to the screen. The format of the
    /// error depends on the exact error kind.
	char* error_string: char*;
};

struct grug_error {
	// Represents the kind of error that occurred
	grug_error_kind kind;
	// name of the function the error happened in, if such a function exists
	char* function_name; 
	// path to the file the error occurred in, if there is such a file
	char* file_path;
	// Source line where the error occurred, if there is such a line.
	//
	// Source line may contain a null character so we need to make it a length
	// based string
	struct {
		char* line;
		size_t len;
	} source;
	// Location of the error within a file, if the error occurred in a file
	struct grug_source_span span;
	// Single line error message
	char* error_message;
	// Formatted error message that can be directly printed
	char* error_string;
};

struct grug_file_info {
	// Full path to the file relative to the mods directory
	char* path;
	/// Filename component of the path
	char* file_name;
	/// first level directory within the mods directory
	// TODO: Check that mods directly within the mods directory (i.e, mods with an empty mod_name) don't
	// cause problems. This is technically disallowed by grug but grugc
	// uses this behavior
	char* mod_name;
	/// Portion of the filename between the '-' and '.'
	char* entity_type;
	/// Portion of the filename before the '-'
	char* entity_name;
	
	/// File id of the resultant file
	/// file_id == INVALID_GRUG_FILE_ID indicates that an error occurred
	grug_file_id file_id;
	
	// the error that occurred
	// only valid if file_id == INVALID_GRUG_FILE_ID
	grug_error error;
	pub(crate) error: MaybeUninit<GrugError<'a>>,
}

struct grug_files {
	struct grug_file_info* files;
	size_t count;
}

// The paths (relative to the mods directory) of every non-.grug file within
// the mods directory that was detected as changed by the most recent call
// to grug_update()
struct grug_resource_paths {
	char** paths;
	size_t count;
}

struct grug_runtime_error_handler {
	void* user_data;
	void (*drop_fn)(void*);
	void (*handler_fn)(
		void* data,
		grug_runtime_error* error;
	);
};

struct grug_export_fn_entry {
	struct grug_string entity_name;
	struct grug_string on_fn_name;
	// Counts up from zero for each export_fn
	grug_export_fn_id id;
};

struct grug_export_fns {
	struct grug_export_fn_entry* entries;
	size_t count;
};

struct grug_file {
	/// fill name of the mod file (ex: ak47-Gun.grug)
	struct grug_string name;
	/// what entity type this file implements (ex: Gun)
	struct grug_string entity_type;
	/// the name of the entity
	struct grug_string entity_name;

	/// file id
	grug_file_id id;

	/// Null if there is no error in this file
	struct grug_error* error;
};

// Free all resource owned by the backend
typedef void (*grug_backend_vtable_drop)(void* backend_data);
/// The AST of a typechecked grug file is provided to let the backend do
/// further transforms and lower to bytecode or even machine code
/// `ast` owns allocations that are freed once this function returns. Ensure
/// all resources (including strings) are copied out before it returns;
/// 
/// The script ids are guaranteed to be in contiguous ascending order.
///
/// If the same script id is returned again, then it means the old script
/// associated with the id should be destroyed and replaced with this one. 
///
/// The entity data of all entities created from the old script should be
/// regenerated
typedef void (*grug_backend_vtable_compile_script)(void* backend_data, grug_file_id file_id, struct grug_ast ast);
/// Initialize the member data of the newly created entity. When this
/// function is called, the member field of `entity` points to garbage and
/// must not be deinitialized. The GrugScriptId to be used is obtained from
/// the file_id member of `entity`. 
///
/// `entity` is pinned until it is deinitialized by a call to
/// `destroy_entity_data` or `insert_file` with the same path as its
/// current GrugScriptId. The reference must be stored as a raw pointer
/// within self so that it can be used during `destroy_entity_data` to
/// check for pointer equality. 
/// It is safe to use that pointer as a &GrugEntity in the meantime.
///
/// Returns false if there was a runtime error during execution
typedef bool (*grug_backend_vtable_init_entity)(void* backend_data, struct grug_state* gst, struct grug_entity* entity); 
/// Deinitialize all the data associated with all entities. The pointers
/// stored during `init_entity` must be used to get access to the entity data.
/// The entities can only be accessed as a &GrugEntity even self is available with an exclusive reference
typedef bool (*grug_backend_vtable_clear_entities)(void* backend_data); 
/// Deinitialize the data associated with `entity`. 
typedef void (*grug_backend_vtable_destroy_entity_data)(void* backend_data, struct grug_entity* entity);
/// Run the on function at index `on_fn_index` of the script associated
/// with `entity`.
///
/// # SAFETY: `values` must point to an array of GrugValues of at least as
/// many elements as the number of arguments to the on_ function
///
/// If the number of arguments is 0, then `values` is allowed to be null
typedef bool (*grug_backend_vtable_call_on_function_raw)(void* backend_data, struct grug_state* gst, struct grug_entity* entity, uint64_t on_fn_index, union grug_value* args); 
/// Run the on function at index `on_fn_index` of the script associated
/// with `entity`.
///
/// # Panics: The length of `values` must exactly match the number of
/// expected arguments to the on_ function
typedef bool (*grug_backend_vtable_call_on_function)(void* backend_data, struct grug_state* gst, struct grug_entity* entity, uint64_t on_fn_index, union grug_value* args, size_t args_len); 

struct grug_backend_vtable {
	grug_backend_vtable_compile_script compile_script;
	grug_backend_vtable_init_entity init_entity;
	grug_backend_vtable_clear_entities clear_entities;
	grug_backend_vtable_destroy_entity_data entity_data;
	grug_backend_vtable_call_on_function_raw call_on_function_raw;
	grug_backend_vtable_call_on_function call_on_function;
    grug_backend_vtable_drop drop;
};

struct grug_backend {
	void* obj;
	struct grug_backend_vtable* vtable;
};

// TODO: This should probably be implementation specific
struct grug_init_settings {
	// TODO: We probably want a way to define the mod_api as a string (at least for prototyping)
	char const* mod_api_path;
	size_t mod_api_path_len;
	char const* mods_dir_path;
	size_t mods_dir_path_len;
	struct grug_runtime_error_handler runtime_error_handler;
	uint64_t poll_interval;
	struct grug_backend backend;
};

struct grug_init_settings grug_default_settings(void);

/// Returns null upon an error and writes to out_error
/// Leaks the data associated with the error
struct grug_state* grug_init(struct grug_init_settings settings, struct grug_error* out_error);

struct grug_error* grug_get_error(struct grug_state* gst);

// returns true if registration is successful
// returns false if not.
//
// Reasons for failure include but are not limited to 
// 	- function was not defined in `mod_api.json`. 
// 	- function has already been registered
//
// This function should be able to provide a user data pointer, but grug-rs
// does not handle that in its main branch yet
struct grug_error* grug_register_host_fn(struct grug_state* gst, char* fn_name, host_fn func);
struct grug_error* grug_register_host_method (struct grug_state* gst, char* class_name, char* fn_name, host_fn func);
struct grug_error* grug_register_reg_fn (struct grug_state* gst, char* fn_name, reg_fn func);
struct grug_error* grug_register_reg_method (struct grug_state* gst, char* class_name, char* fn_name, reg_fn func);

// Returns true if all game functions defined in mod_api.json are registered
struct grug_error* grug_all_host_functions_registered(struct grug_state* gst);

// Get the on_fn_id for a particular on_ function for a particular entity
// returns INVALID_GRUG_EXPORT_FN_ID if an error occurred. 
// call grug_get_error to get the error in that case
grug_export_fn_id grug_get_export_fn_id(struct grug_state* gst, const char* entity_type, const char* on_fn_name);

// Returns a list of all the fn ids for the mod_api.json
struct grug_export_fns grug_get_fn_ids(struct grug_state* gst);

// The mode a compiled file's code runs in. The mode is decided when the file
// compiles and travels with the compiled file, so a host decides it per file and
// never per state: two files of one state can run in different modes, and a file
// that is recompiled in another mode runs in that one from then on. Switching a
// whole mod's mode is therefore a recompile of its files, not a state-wide
// switch.
//
// GRUG_MODE_SAFE is the sandbox and is what every file gets unless the host asks
// for the other mode:
//
//	- an on function that runs longer than the time limit (100 ms) is stopped
//	  with a time limit error,
//	- grug code that recurses deeper than the recursion limit (100 call frames)
//	  is stopped with a stack overflow error,
//	- a host function error unwinds the grug code that called the host function.
//
// GRUG_MODE_UNSAFE skips exactly those three checks and nothing else, which is
// what a host grants a mod for speed. Everything else a host observes is
// unchanged: the same file compiles to the same program, a compile error is the
// same error, values and the mod API behave the same way, and a host function
// error is still reported to the runtime error handler. What unsafe mode drops
// is the unwinding, so the calling script carries on with the value the host
// function returned instead of being abandoned. A script that recursed too
// deeply can therefore exhaust the process stack and one that never returns can
// hang the process, which is why a host must only grant unsafe mode to code the
// user trusts.
enum grug_mode {
	GRUG_MODE_SAFE = 0,
	GRUG_MODE_UNSAFE = 1,
};

// Decides the mode of one mod's files, which is how a host tells grug which
// files are unsafe. See struct grug_compile_settings.
//
// mod_name is mod_name_len bytes and need not be null terminated. It is the
// first directory component of a file's path relative to the mods directory,
// exactly as grug_file_info.mod_name reports it, or empty for a file directly
// within the mods directory. Returning true compiles that mod's files in
// GRUG_MODE_UNSAFE.
typedef bool (*grug_is_unsafe_mod_fn)(void* user_data, char const* mod_name, size_t mod_name_len);

// The mode every file one compile call compiles runs in.
//
// grug's mode is per file, so a call that compiles many files takes the whole
// decision rather than one mode. The decision is by mod, so a file's mode stays
// its mod's mode however the mod's files change: a file that is hot reloaded or
// added later asks the same question and gets the same answer, without the host
// naming that new file.
//
// is_unsafe_mod is called on the thread that made the compile call, once per
// file that call installs, and must give the same answer for the same mod name
// for the length of that call. It is called with the empty name for a file
// directly within the mods directory, so a host can leave those safe by
// answering false for it. A NULL is_unsafe_mod is safe for every file, which is
// what a host that grants nothing passes.
struct grug_compile_settings {
	grug_is_unsafe_mod_fn is_unsafe_mod;
	void* user_data;
};

// Compiles a single file from the mods directory
grug_file_id grug_compile_file(struct grug_state* gst, const char* path, struct grug_compile_settings settings);

// Converts a grug source buffer into the canonical typed text IR (`grir`).
//
// `path` is relative to the mods directory, exactly like grug_compile_file's,
// since the file name names the entity type whose on functions the file is
// checked against. `grug_text` is the file's source, and the output is null
// terminated in a buffer that must hold the IR plus its null byte. Returns
// true when the file does not compile, in which case grug_get_error reports
// why, and false when the IR was written.
bool grug_to_grir(struct grug_state* gst, char const* path, char const* grug_text, char* output_grir, size_t output_grir_len);

// compiles all files in the mods directory and returns the file info for them
// the returned grug_files only exists until the next call to grug_update
struct grug_files grug_compile_all_files(struct grug_state* gst, struct grug_compile_settings settings);

// recompiles all files that have been updated since the last call to grug_update
// the returned grug_files only exists until the next call to grug_update
struct grug_files grug_update(struct grug_state* gst, struct grug_compile_settings settings);

// Returns the paths (relative to the mods directory) of every non-.grug
// file within the mods directory that changed since the last call to
// grug_update(). This includes files that are never referenced by a
// `resource` string inside any .grug script (e.g. an auto-discovered
// texture, .lang file, or JSON file): resource strings no longer register
// a file watch, they are only used to validate that a resource exists at
// compile time.
// the returned grug_resource_paths only exists until the next call to grug_update
struct grug_resource_paths grug_get_updated_resources(struct grug_state* gst);

// Compile a file from a string. Useful for prototypeing or for built in scripts
// If it overlaps with a path on the actual filesystem, it is given the same id as that path
grug_file_id grug_compile_file_from_str_TODO(struct grug_state* gst, const char* path, char* file_text);

// Converts grug source text to its json ast. A null or small out_json only writes the size it
// needs to out_json_len, which is the capacity on entry and the bytes needed on return.
bool grug_to_json(struct grug_state* gst, const char* file_path, const char* grug_text, char* out_json, size_t* out_json_len);

// Converts a json grug ast back to grug source text, with the buffer rules of grug_to_json.
bool json_to_grug(struct grug_state* gst, const char* json_text, char* out_grug, size_t* out_grug_len);

// Instantiate an entity from a script
grug_entity_handle grug_create_entity(struct grug_state* gst, grug_file_id script);

// Gets the entity data of an entity. It is UB to pass in an invalid handle
struct grug_entity* grug_entity_get_data(struct grug_state* gst, grug_entity_handle entity);
// Destroy the data associated with an entity
// It is UB to pass in an invalid handle
// Whether the entity was allocated by this state and has now been destroyed,
// so a consumer can tell a destroy that happened from one that did not.
bool grug_deinit_entity(struct grug_state* gst, grug_entity_handle entity);

// Destroy a grug state and free all its resources
void grug_deinit(struct grug_state* gst);

// returns false if on function could not be executed, if the id given isn't an entity, or if there was a runtime error
// `args` can be NULL if there are no arguments
bool grug_call_export_function_raw_TODO(struct grug_state* gst, grug_entity_handle entity, grug_export_fn_id on_fn_id, union grug_value* args);
bool grug_call_export_function(struct grug_state* gst, grug_entity_handle entity, grug_export_fn_id on_fn_id, union grug_value* args, size_t args_len);

void grug_set_runtime_error(struct grug_state* gst, char const* message);

#define GRUG_CALL_ARGLESS(_state, _entity, _on_fn_id) \
		grug_call_on_function(_state, _entity, _on_fn_id, NULL, 0); \

#define GRUG_CALL(_state, _entity, _on_fn_id, _args_count, ...) \
		grug_call_on_function(_state, _entity, _on_fn_id, (union grug_value[]) {__VA_ARGS__}, _args_count); \

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wunused-function"
static inline union grug_value GRUG_ARG_NUMBER(double v)      {union grug_value r; r._number = v; return r;}
static inline union grug_value GRUG_ARG_BOOL(bool v)          {union grug_value r; r._bool = v  ; return r;}
static inline union grug_value GRUG_ARG_STRING(char const* v) {union grug_value r; r._string = v; return r;}
static inline union grug_value GRUG_ARG_ID(grug_object_id v)  {union grug_value r; r._id = v    ; return r;}
#pragma GCC diagnostic pop
#ifdef __cplusplus
}
#endif
