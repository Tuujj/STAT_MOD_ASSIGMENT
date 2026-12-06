git fetch origin && git switch cleanup/02-model-training && git pull --ff-only
pbpaste > R/02_model_training.R
git add R/02_model_training.R
git commit -m "02_model_training.R: cut bloat, results unchanged"
git push