# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
require 'net/http'
require 'uri'

USERNAME = ENV.fetch('INFERNO_USERNAME', 'inferno-user')
PASSWORD = ENV.fetch('INFERNO_PASSWORD', 'inferno-pw')

def fetch(uri, limit: 5)
  raise 'too many redirects' if limit.zero?

  response = Net::HTTP.get_response(uri)
  return response unless response.is_a?(Net::HTTPRedirection)

  fetch(URI.join(uri.to_s, response['location']), limit: limit - 1)
end

authorize_url = ARGV[0]
abort 'usage: authorize.rb <authorization_url>' if authorize_url.to_s.empty?

uri = URI.parse(authorize_url)
form = fetch(uri)
abort "authorize answered #{form.code}: #{form.body[0, 300]}" unless form.is_a?(Net::HTTPSuccess)

# the opaque handle standing for the validated request
handle = form.body[/name="login" value="([^"]*)"/, 1]
abort "no login handle in the authorize response:\n#{form.body[0, 400]}" if handle.nil?

# The form posts to the endpoint it was served from.
submit_uri = URI.join(uri.to_s, 'authorize')
response = Net::HTTP.post_form(submit_uri,
                               'login' => handle,
                               'username' => USERNAME,
                               'password' => PASSWORD)

unless response.is_a?(Net::HTTPRedirection)
  abort "login did not redirect (#{response.code}) -- wrong credentials?"
end

# following the redirect hands the code to Inferno
location = response['location']
warn "redirecting to #{location[0, 110]}..."
fetch(URI.parse(location))
