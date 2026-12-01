from pathlib import Path
import shutil
import kagglehub

# Download latest version from Kaggle (no account required for public datasets)
cache_path = Path(kagglehub.dataset_download("arjunbhasin2013/ccdata"))

# Save CSV into project-local data/raw/
project_root = Path(__file__).resolve().parents[1]
raw_dir = project_root / "data" / "raw"
raw_dir.mkdir(parents=True, exist_ok=True)

for file in cache_path.glob("*.csv"):
    dest = raw_dir / file.name
    shutil.copy2(file, dest)
    print(f"Saved: {dest}")
