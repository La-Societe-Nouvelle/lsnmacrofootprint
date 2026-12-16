# La Societe Nouvelle
#
# Python bridge for Timestral-5M forecasting (Mistral AI), called from R via
# reticulate through utils_timestral_forecasts.R.

import os

# Plain HTTP download from Hugging Face (tested configuration), unless set otherwise.
os.environ.setdefault("HF_HUB_DISABLE_XET", "1")

import numpy as np
from timestral import TimestralForecaster


def timestral_load_module(model_id, revision):
    # Downloads and caches weights on first call. Reuse across series.
    return TimestralForecaster.from_pretrained(model_id, device="cpu", revision=revision)


def timestral_predict(module, values, prediction_length):
    # Returns prediction_length values (median forecast, deterministic).
    values = np.asarray(values, dtype="float64")

    forecast = module.forecast(values[None, None, :], prediction_length=int(prediction_length))

    return forecast.median.cpu().numpy()[0, 0].tolist()
