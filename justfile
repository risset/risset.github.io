build:
	ox-hugo-export
	hugo --baseURL=https://risset.github.io

run:
	ox-hugo-export
	hugo serve -D -p 8000 --baseURL=http://localhost:8000
