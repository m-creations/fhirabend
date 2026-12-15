# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
require 'inferno'

use Rack::Static,
    urls: Inferno::Utils::StaticAssets.static_assets_map,
    root: Inferno::Utils::StaticAssets.inferno_path

Inferno::Application.finalize!

use Inferno::Utils::Middleware::RequestLogger

run Inferno::Web.app
