from django.db import models


class Author(models.Model):
    name = models.CharField(max_length=100)


class Book(models.Model):
    """A title in the catalog."""

    title = models.CharField(max_length=200)
    authors = models.ManyToManyField(Author)
    price = models.DecimalField(max_digits=6, decimal_places=2)
