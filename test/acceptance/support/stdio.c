#include <erl_nif.h>
#include <windows.h>
#include <io.h>

static ERL_NIF_TERM close_output(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[])
{
    HANDLE output = GetStdHandle(STD_OUTPUT_HANDLE);
    HANDLE error = GetStdHandle(STD_ERROR_HANDLE);
    _close(1);
    _close(2);
    if (output != NULL && output != INVALID_HANDLE_VALUE) CloseHandle(output);
    if (error != NULL && error != INVALID_HANDLE_VALUE && error != output) CloseHandle(error);
    SetStdHandle(STD_OUTPUT_HANDLE, NULL);
    SetStdHandle(STD_ERROR_HANDLE, NULL);
    return enif_make_atom(env, "nil");
}
static ErlNifFunc functions[] = {{"close_output", 0, close_output, 0}};
ERL_NIF_INIT(acceptance_stdio_ffi, functions, NULL, NULL, NULL, NULL)
