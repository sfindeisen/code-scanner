from django.core.management.base import BaseCommand
from django.db.models import F

from books.models import Book


class Command(BaseCommand):
    help = "Reduce all prices by a tenth."

    def handle(self, *args, **options):
        Book.objects.update(price=F("price") * 9 / 10)
