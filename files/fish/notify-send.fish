# SPDX-FileCopyrightText: 2026 Kristoffer Balintona <krisbalintona@gmail.com>
#
# SPDX-License-Identifier: GPL-3.0-or-later

function notify-send
    wsl-notify-send.exe --category "$WSL_DISTRO_NAME" $argv
end
