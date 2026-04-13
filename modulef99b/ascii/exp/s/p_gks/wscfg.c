#include <gks/ansicgks.h>
#include "underscore.h"

call(wscfg)(px,py,x,y)
int *x;
int *px;
int *y;
int *py;
{
Gks_ws_config config;

config = gks_ws_config_get_installed("sun_tool");
gks_ws_config_set(config,
GKS_TOOL_X, *px,
GKS_TOOL_Y, *py,
GKS_TOOL_WIDTH, *x,
GKS_TOOL_HEIGHT, *y,
/*
GKS_TOOL_LABEL, mes,
*/
GKS_PANEL, GKS_CREATE,
GKS_TEXTSW ,GKS_CREATE,
GKS_MSG_WIN_SIZE, 1,
0);
gks_ws_config_install(config);
gks_ws_config_destroy(config);
}
