build:
	ox-hugo-export
	hugo --baseURL=https://risset.github.io

run:
	ox-hugo-export
	hugo serve -D -p 3000 --baseURL=http://localhost:3000
