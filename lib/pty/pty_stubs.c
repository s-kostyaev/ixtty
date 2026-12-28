#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

extern char **environ;

#ifdef __APPLE__
#include <util.h>
#else
#include <pty.h>
#endif

static void close_fds_above_stderr(void) {
  long max_fd = sysconf(_SC_OPEN_MAX);
  if (max_fd < 0 || max_fd > 4096) max_fd = 4096;
  for (int fd = 3; fd < (int)max_fd; fd++) {
    close(fd);
  }
}

CAMLprim value ixtty_pty_spawn(
    value v_argv,
    value v_env_pairs,
    value v_cwd,
    value v_rows,
    value v_cols) {
  CAMLparam5(v_argv, v_env_pairs, v_cwd, v_rows, v_cols);
  CAMLlocal1(res);

  mlsize_t argc = Wosize_val(v_argv);
  if (argc == 0) {
    caml_invalid_argument("ixtty_pty_spawn: empty argv");
  }

  char **argv = (char **)calloc(argc + 1, sizeof(char *));
  if (!argv) caml_failwith("ixtty_pty_spawn: out of memory");
  for (mlsize_t i = 0; i < argc; i++) {
    argv[i] = strdup(String_val(Field(v_argv, i)));
    if (!argv[i]) {
      for (mlsize_t j = 0; j < i; j++) free(argv[j]);
      free(argv);
      caml_failwith("ixtty_pty_spawn: out of memory");
    }
  }
  argv[argc] = NULL;

  mlsize_t n_env = Wosize_val(v_env_pairs);
  char **env_keys = NULL;
  char **env_vals = NULL;
  if (n_env > 0) {
    env_keys = (char **)calloc(n_env, sizeof(char *));
    env_vals = (char **)calloc(n_env, sizeof(char *));
    for (mlsize_t i = 0; i < n_env; i++) {
      value pair = Field(v_env_pairs, i);
      env_keys[i] = strdup(String_val(Field(pair, 0)));
      env_vals[i] = strdup(String_val(Field(pair, 1)));
    }
  }

  const char *cwd = NULL;
  char *cwd_copy = NULL;
  if (Is_block(v_cwd)) {
    cwd_copy = strdup(String_val(Field(v_cwd, 0)));
    cwd = cwd_copy;
  }

  struct winsize ws;
  memset(&ws, 0, sizeof(ws));
  ws.ws_row = (unsigned short)Int_val(v_rows);
  ws.ws_col = (unsigned short)Int_val(v_cols);

  int master = -1;
  int slave = -1;
  if (openpty(&master, &slave, NULL, NULL, &ws) < 0) {
    int err = errno;
    for (mlsize_t i = 0; i < argc; i++) free(argv[i]);
    free(argv);
    for (mlsize_t i = 0; i < n_env; i++) { free(env_keys[i]); free(env_vals[i]); }
    free(env_keys); free(env_vals);
    free(cwd_copy);
    unix_error(err, "openpty", Nothing);
  }

  fcntl(master, F_SETFD, FD_CLOEXEC);
  fcntl(slave, F_SETFD, FD_CLOEXEC);

  pid_t pid = fork();
  if (pid < 0) {
    int err = errno;
    close(master);
    close(slave);
    for (mlsize_t i = 0; i < argc; i++) free(argv[i]);
    free(argv);
    for (mlsize_t i = 0; i < n_env; i++) { free(env_keys[i]); free(env_vals[i]); }
    free(env_keys); free(env_vals);
    free(cwd_copy);
    unix_error(err, "fork", Nothing);
  }

  if (pid == 0) {
    /* Child process */
    close(master);
    if (setsid() < 0) _exit(126);
    if (ioctl(slave, TIOCSCTTY, 0) < 0) {
      /* Continue even if TIOCSCTTY fails in restricted containers */
    }
    dup2(slave, STDIN_FILENO);
    dup2(slave, STDOUT_FILENO);
    dup2(slave, STDERR_FILENO);
    close_fds_above_stderr();

    /* Reset signal dispositions to default */
    signal(SIGINT, SIG_DFL);
    signal(SIGQUIT, SIG_DFL);
    signal(SIGTERM, SIG_DFL);
    signal(SIGPIPE, SIG_DFL);
    signal(SIGCHLD, SIG_DFL);
    signal(SIGTSTP, SIG_DFL);
    signal(SIGTTIN, SIG_DFL);
    signal(SIGTTOU, SIG_DFL);

    setenv("TERM", "xterm-256color", 1);
    setenv("COLORTERM", "truecolor", 1);
    for (mlsize_t i = 0; i < n_env; i++) {
      if (env_keys[i] && env_vals[i]) {
        setenv(env_keys[i], env_vals[i], 1);
      }
    }

    if (cwd != NULL && chdir(cwd) < 0) {
      fprintf(stderr, "ixtty: chdir(%s) failed: %s\n", cwd, strerror(errno));
      _exit(126);
    }

    execvp(argv[0], argv);
    fprintf(stderr, "ixtty: execvp(%s) failed: %s\n", argv[0], strerror(errno));
    _exit(127);
  }

  /* Parent process */
  close(slave);
  int flags = fcntl(master, F_GETFL, 0);
  if (flags >= 0) {
    fcntl(master, F_SETFL, flags | O_NONBLOCK);
  }

  for (mlsize_t i = 0; i < argc; i++) free(argv[i]);
  free(argv);
  for (mlsize_t i = 0; i < n_env; i++) { free(env_keys[i]); free(env_vals[i]); }
  free(env_keys); free(env_vals);
  free(cwd_copy);

  res = caml_alloc_tuple(2);
  Store_field(res, 0, Val_int(master));
  Store_field(res, 1, Val_int((int)pid));
  CAMLreturn(res);
}

CAMLprim value ixtty_pty_set_winsize(value v_fd, value v_rows, value v_cols) {
  CAMLparam3(v_fd, v_rows, v_cols);
  struct winsize ws;
  memset(&ws, 0, sizeof(ws));
  ws.ws_row = (unsigned short)Int_val(v_rows);
  ws.ws_col = (unsigned short)Int_val(v_cols);
  if (ioctl(Int_val(v_fd), TIOCSWINSZ, &ws) < 0) {
    uerror("TIOCSWINSZ", Nothing);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_pty_killpg(value v_pid, value v_sig_tag) {
  CAMLparam2(v_pid, v_sig_tag);
  pid_t pid = (pid_t)Int_val(v_pid);
  int sig = SIGTERM;
  switch (Int_val(v_sig_tag)) {
  case 0: sig = SIGINT; break;
  case 1: sig = SIGTERM; break;
  case 2: sig = SIGKILL; break;
  case 3: sig = SIGHUP; break;
  case 4: sig = SIGSTOP; break;
  case 5: sig = SIGCONT; break;
  case 6: sig = SIGWINCH; break;
  default: sig = SIGTERM; break;
  }
  if (pid > 0) {
    if (kill(-pid, sig) < 0 && errno != ESRCH) {
      /* Fallback to direct pid if process group is gone */
      kill(pid, sig);
    }
  }
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_pty_waitpid_nohang(value v_pid) {
  CAMLparam1(v_pid);
  CAMLlocal2(res, inner);
  int status = 0;
  pid_t r = waitpid((pid_t)Int_val(v_pid), &status, WNOHANG);
  if (r <= 0) {
    CAMLreturn(Val_int(0)); /* None */
  }
  /* Some (is_signaled, code_or_sig) */
  inner = caml_alloc_tuple(2);
  if (WIFEXITED(status)) {
    Store_field(inner, 0, Val_bool(0));
    Store_field(inner, 1, Val_int(WEXITSTATUS(status)));
  } else if (WIFSIGNALED(status)) {
    Store_field(inner, 0, Val_bool(1));
    Store_field(inner, 1, Val_int(WTERMSIG(status)));
  } else {
    Store_field(inner, 0, Val_bool(0));
    Store_field(inner, 1, Val_int(0));
  }
  res = caml_alloc(1, 0);
  Store_field(res, 0, inner);
  CAMLreturn(res);
}

CAMLprim value ixtty_tty_raw_enter(value v_fd) {
  CAMLparam1(v_fd);
  CAMLlocal1(res);
  struct termios orig;
  int fd = Int_val(v_fd);
  if (tcgetattr(fd, &orig) < 0) {
    uerror("tcgetattr", Nothing);
  }
  struct termios raw = orig;
  cfmakeraw(&raw);
  if (tcsetattr(fd, TCSANOW, &raw) < 0) {
    uerror("tcsetattr", Nothing);
  }
  res = caml_alloc_initialized_string(sizeof(struct termios), (const char *)&orig);
  CAMLreturn(res);
}

CAMLprim value ixtty_tty_restore(value v_fd, value v_saved) {
  CAMLparam2(v_fd, v_saved);
  if (caml_string_length(v_saved) == sizeof(struct termios)) {
    struct termios orig;
    memcpy(&orig, String_val(v_saved), sizeof(struct termios));
    tcsetattr(Int_val(v_fd), TCSANOW, &orig);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value ixtty_tty_get_winsize(value v_fd) {
  CAMLparam1(v_fd);
  CAMLlocal1(res);
  struct winsize ws;
  memset(&ws, 0, sizeof(ws));
  if (ioctl(Int_val(v_fd), TIOCGWINSZ, &ws) < 0) {
    ws.ws_row = 24;
    ws.ws_col = 80;
  }
  res = caml_alloc_tuple(2);
  Store_field(res, 0, Val_int(ws.ws_row > 0 ? ws.ws_row : 24));
  Store_field(res, 1, Val_int(ws.ws_col > 0 ? ws.ws_col : 80));
  CAMLreturn(res);
}

CAMLprim value ixtty_spawn_detached(value v_argv) {
  CAMLparam1(v_argv);
  mlsize_t argc = Wosize_val(v_argv);
  if (argc == 0) caml_invalid_argument("ixtty_spawn_detached: empty argv");

  char **argv = (char **)calloc(argc + 1, sizeof(char *));
  if (!argv) caml_failwith("ixtty_spawn_detached: out of memory");
  for (mlsize_t i = 0; i < argc; i++) {
    argv[i] = strdup(String_val(Field(v_argv, i)));
  }
  argv[argc] = NULL;

  posix_spawn_file_actions_t actions;
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, "/dev/null", O_RDONLY, 0);
  posix_spawn_file_actions_addopen(&actions, STDOUT_FILENO, "/dev/null", O_WRONLY, 0);
  posix_spawn_file_actions_addopen(&actions, STDERR_FILENO, "/dev/null", O_WRONLY, 0);

  posix_spawnattr_t attr;
  posix_spawnattr_init(&attr);
  short flags = 0;
#ifdef POSIX_SPAWN_SETSID
  flags |= POSIX_SPAWN_SETSID;
#endif
  posix_spawnattr_setflags(&attr, flags);

  pid_t pid = 0;
  int rc = posix_spawnp(&pid, argv[0], &actions, &attr, argv, environ);

  posix_spawnattr_destroy(&attr);
  posix_spawn_file_actions_destroy(&actions);
  for (mlsize_t i = 0; i < argc; i++) free(argv[i]);
  free(argv);

  if (rc != 0) {
    unix_error(rc, "posix_spawnp", Nothing);
  }
  CAMLreturn(Val_int((int)pid));
}
