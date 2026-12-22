# Deploying jj playground on Linode with Caddy

The app compiles to static files in `public/` (`index.html`, `styles.css`, and `app.js`).
Caddy serves them and automatically provisions and renews Let's Encrypt HTTPS certificates.

## 1. Build locally

```bash
make build-opt
```

This creates an optimized `public/app.js`.

## 2. Install Caddy on your Linode (Ubuntu/Debian)

```bash
sudo apt install -y debian-keyring debian-archive-keyring apt-transport-https curl
curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/gpg.key' | sudo gpg --dearmor -o /usr/share/keyrings/caddy-stable-archive-keyring.gpg
curl -1sLf 'https://dl.cloudsmith.io/public/caddy/stable/debian.deb.txt' | sudo tee /etc/apt/sources.list.d/caddy-stable.list
sudo apt update && sudo apt install -y caddy
```

Ensure ports `80` and `443` are open in your Linode firewall / `ufw`, and your domain's DNS `A` record points to your Linode's IP.

## 3. Upload static files

```bash
ssh user@your-linode "sudo mkdir -p /srv/jj-playground && sudo chown \$USER:\$USER /srv/jj-playground"
rsync -avz --delete public/ user@your-linode:/srv/jj-playground/
```

## 4. Configure Caddy

1. Edit `Caddyfile` and replace `jj-playground.example.com` with your real domain.
2. Copy it to `/etc/caddy/Caddyfile`:

```bash
scp Caddyfile user@your-linode:/tmp/Caddyfile
ssh user@your-linode "sudo mv /tmp/Caddyfile /etc/caddy/Caddyfile && sudo systemctl reload caddy"
```

Caddy automatically obtains and renews your TLS certificate. Check status with:

```bash
sudo systemctl status caddy
sudo journalctl -u caddy -n 50
```
