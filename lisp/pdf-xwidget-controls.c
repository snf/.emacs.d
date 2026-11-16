/* Install PDF controls inside WebKit's otherwise inaccessible PDF.js frame. */
#include <emacs-module.h>
#include <webkit2/webkit2.h>
#include <stdlib.h>

int plugin_is_GPL_compatible;
static int view_count;

static void install(GtkWidget *widget, gpointer data)
{
  const char *source = data;
  if (WEBKIT_IS_WEB_VIEW(widget)) {
    view_count++;
    WebKitUserContentManager *manager =
      webkit_web_view_get_user_content_manager(WEBKIT_WEB_VIEW(widget));
    const char *previous = g_object_get_data(G_OBJECT(manager), "emacs-pdf-source");
    if (g_strcmp0(previous, source) == 0) return;
    WebKitUserScript *old = g_object_get_data(G_OBJECT(manager), "emacs-pdf-script");
    if (old) webkit_user_content_manager_remove_script(manager, old);
    WebKitUserScript *script = webkit_user_script_new(
      source, WEBKIT_USER_CONTENT_INJECT_ALL_FRAMES,
      WEBKIT_USER_SCRIPT_INJECT_AT_DOCUMENT_START, NULL, NULL);
    webkit_user_content_manager_add_script(manager, script);
    g_object_set_data_full(G_OBJECT(manager), "emacs-pdf-script", script,
                          (GDestroyNotify)webkit_user_script_unref);
    g_object_set_data_full(G_OBJECT(manager), "emacs-pdf-source",
                          g_strdup(source), g_free);
  } else if (GTK_IS_CONTAINER(widget)) {
    gtk_container_forall(GTK_CONTAINER(widget), install, data);
  }
}

static emacs_value install_script(emacs_env *env, ptrdiff_t nargs,
                                 emacs_value *args, void *data)
{
  (void)nargs; (void)data;
  ptrdiff_t size = 0;
  if (!env->copy_string_contents(env, args[0], NULL, &size))
    return env->intern(env, "nil");
  char *source = malloc(size);
  if (!source) return env->intern(env, "nil");
  if (!env->copy_string_contents(env, args[0], source, &size)) {
    free(source);
    return env->intern(env, "nil");
  }
  GList *windows = gtk_window_list_toplevels();
  view_count = 0;
  for (GList *entry = windows; entry; entry = entry->next)
    install(GTK_WIDGET(entry->data), source);
  g_list_free(windows);
  free(source);
  return env->make_integer(env, view_count);
}

int emacs_module_init(struct emacs_runtime *runtime)
{
  emacs_env *env = runtime->get_environment(runtime);
  emacs_value args[] = {
    env->intern(env, "pdf-xwidget--install-frame-script"),
    env->make_function(env, 1, 1, install_script,
                       "Install SCRIPT for future loads in WebKit frames.", NULL)
  };
  env->funcall(env, env->intern(env, "fset"), 2, args);
  return 0;
}
