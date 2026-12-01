import pandas as pd
import numpy as np

containers = pd.read_csv("day01/input", names = ["container"])

# Part I
np.prod(containers["container"].value_counts().head(3).index.to_numpy())

# Part II
np.prod(containers["container"].value_counts().tail(3).index.to_numpy())
