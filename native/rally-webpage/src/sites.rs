//! What site an address is of.

/// `https://host` or `https://host:port`, in small letters and without the scheme's usual port, or nothing for what is no plain web address. The web view
/// gives addresses in the standard form already, so what is not in it is refused and not put right.
pub fn origin(address: &str) -> Option<String> {
    let (scheme, rest) = address.split_once("://")?;
    let scheme = scheme.to_ascii_lowercase();
    let usual = match scheme.as_str() { "https" => "443", "http" => "80", _ => return None };
    let place = rest.split(['/', '?', '#']).next()?;
    if place.is_empty() || !place.bytes().all(|b| b.is_ascii_alphanumeric() || b".-_:[]".contains(&b)) { return None }
    let place = place.to_ascii_lowercase();
    let (host, port) = match place.rsplit_once(':') {
        Some((h, p)) if p.bytes().all(|b| b.is_ascii_digit()) && (!h.contains(':') || h.ends_with(']')) => (h, p),
        _ => (place.as_str(), ""),
    };
    if host.is_empty() { return None }
    Some(if port.is_empty() || port == usual { format!("{}://{}", scheme, host) } else { format!("{}://{}:{}", scheme, host, port) })
}

#[cfg(test)]
mod tests {
    use super::origin;
    #[test]
    fn an_address_has_the_site_that_it_goes_to() {
        for (address, site) in [
            ("https://docs.example.org/a?b#c", "https://docs.example.org"), ("HTTPS://Docs.Example.org", "https://docs.example.org"),
            ("https://example.org:443/", "https://example.org"), ("http://example.org:443/", "http://example.org:443"), ("http://127.0.0.1:8080/x", "http://127.0.0.1:8080"),
            ("http://[::1]:80/", "http://[::1]"), ("http://[::1]/", "http://[::1]"), ("https://example.org?u=https://other.org", "https://example.org"),
        ] { assert_eq!(origin(address).as_deref(), Some(site), "{}", address) }
        for address in ["", "about:blank", "file:///etc/passwd", "javascript:alert(1)", "https://", "https:///a", "https://docs.example.org@other.org/",
                        "https://docs.example.org\\@other.org/", "https://a b/", "ftp://example.org/", "https://:80/", "data:text/html,https://example.org"] {
            assert_eq!(origin(address), None, "{}", address)
        }
    }
}
